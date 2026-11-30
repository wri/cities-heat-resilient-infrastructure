#!/usr/bin/env Rscript
# run-scenarios.R
#
# Plan syntax (block-style):
#
#   CITY@AOI|aoi_path=DEFAULT_OR_URL|copy_baseline=AOI_NAME_OR_BOOL:
#     infra:scenario[flags],
#     infra:scenario[flags];
#   CITY2@AOI2|aoi_path="https://.../aoi.geojson"|copy_baseline=false:
#     infra:scenario[flags];
#   CITY3@AOI3:
#     infra:scenario[flags]
#
# Notes:
# - aoi_path is OPTIONAL. If omitted (or given as aoi_path="" / aoi_path=DEFAULT)
#   the block uses --default_aoi_path_template, i.e.
#   city_projects/{CITY}/{AOI}/scenarios/baseline/baseline/aoi__baseline__baseline.geojson
#   in the wri-cities-tcm bucket.
# - Each block can optionally set copy_baseline=... (false/true/AOI_NAME).
# - If copy_baseline is omitted in a block, --copy_baseline is used as fallback.
# - aoi_path can be quoted with "..." or '...' to make it shell-friendly.
# - {CITY} and {AOI} placeholders are supported in BOTH DEFAULT template and custom aoi URLs.
#
# Flags:
#   g = generate scenario data
#   d = download data
#   c = run CTCM
#   p = process CTCM data
#
# Example:
# EC2_TERMINATE_ON_COMPLETE=true Rscript run-scenarios.R \
#   --plan 'BRA-Campinas@accelerator_area|aoi_path=DEFAULT|copy_baseline=urban_extent:
#             trees:pedestrian-achievable-90pctl[gdcu],
#             cool-roofs:all-buildings[dcu],
#             shade-structures:all-parks[gdcu];
#           ZAF-Cape_Town@corridors-of-excellence|aoi_path="DEFAULT"|copy_baseline=false:
#             trees:custom-scenario[gdcu]' \
#   --copy_baseline false

suppressPackageStartupMessages({
  library(optparse)
  library(here)
  library(terra)
  library(sf)
  library(tidyverse)
  library(glue)
})

# -----------------------------
# CLI
# -----------------------------
option_list <- list(
  make_option("--plan", type = "character",
              help = "Block-style plan (required). See header in script."),
  make_option("--default_aoi_path_template", type = "character",
              default = "https://wri-cities-tcm.s3.us-east-1.amazonaws.com/city_projects/{CITY}/{AOI}/scenarios/baseline/baseline/aoi__baseline__baseline.geojson",
              help = "Template used when a block omits aoi_path or sets aoi_path=DEFAULT. Supports {CITY} and {AOI}."),
  make_option("--copy_baseline", type = "character",
              default = "false",
              help = "Global fallback when a block omits copy_baseline. Accepts false/true or AOI name; true maps to urban_extent. (default: false)")
)

opts <- parse_args(OptionParser(option_list = option_list))

required <- c("plan")
missing <- required[!nzchar(unlist(opts[required]))]
if (length(missing) > 0) stop("Missing required argument(s): ", paste(missing, collapse = ", "))

default_aoi_path_template <- opts$default_aoi_path_template

global_copy_baseline_raw <- trimws(opts$copy_baseline)


# -----------------------------
# Constants / deps
# -----------------------------
bucket   <- "wri-cities-tcm"
aws_http <- "https://wri-cities-tcm.s3.us-east-1.amazonaws.com"
s3 <- paws::s3()

source(here("tiling-scripts", "utils.R"))
source(here("tiling-scripts", "CTCM-functions.R"))
source(here("tiling-scripts", "post-processing-functions.R"))
source(here("tiling-scripts", "metrics-functions.R"))

Sys.setenv(
  GDAL_HTTP_MAX_RETRY = "20",
  GDAL_HTTP_RETRY_DELAY = "2",
  CPL_VSIL_CURL_ALLOWED_EXTENSIONS = ".tif,.tiff,.geojson",
  GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR"
)

# -----------------------------
# Helpers
# -----------------------------
strip_outer_quotes <- function(x) {
  x <- trimws(x)
  if (grepl('^".*"$', x)) return(sub('^"(.*)"$', "\\1", x))
  if (grepl("^'.*'$", x)) return(sub("^'(.*)'$", "\\1", x))
  x
}

resolve_aoi_path <- function(city, aoi_name, aoi_spec, default_template) {
  aoi_spec <- strip_outer_quotes(aoi_spec)
  tpl <- if (toupper(trimws(aoi_spec)) == "DEFAULT") default_template else aoi_spec
  tpl <- gsub("\\{CITY\\}", city, tpl)
  tpl <- gsub("\\{AOI\\}", aoi_name, tpl)
  tpl
}

parse_copy_baseline_setting <- function(raw, default_aoi_name = "urban_extent") {
  raw <- strip_outer_quotes(raw)
  raw <- trimws(raw)
  if (!nzchar(raw)) {
    return(list(enabled = FALSE, aoi_name = NULL, raw = raw))
  }
  low <- tolower(raw)
  if (low %in% c("false", "f", "0", "no", "n")) {
    return(list(enabled = FALSE, aoi_name = NULL, raw = raw))
  }
  if (low %in% c("true", "t", "1", "yes", "y")) {
    return(list(enabled = TRUE, aoi_name = default_aoi_name, raw = raw))
  }
  list(enabled = TRUE, aoi_name = raw, raw = raw)
}

find_block_header_split <- function(block_text) {
  chars <- strsplit(block_text, "", fixed = TRUE)[[1]]
  in_quote <- FALSE
  quote_char <- ""
  
  for (i in seq_along(chars)) {
    ch <- chars[[i]]
    if (ch %in% c("'", "\"")) {
      if (!in_quote) {
        in_quote <- TRUE
        quote_char <- ch
      } else if (quote_char == ch) {
        in_quote <- FALSE
        quote_char <- ""
      }
    }
    
    if (!in_quote && ch == ":") {
      rest <- if (i < length(chars)) paste(chars[(i + 1):length(chars)], collapse = "") else ""
      if (grepl("^\\s*[A-Za-z0-9_-]+\\s*:\\s*[^\\[]+\\[[A-Za-z]+\\]", rest, perl = TRUE)) {
        return(i)
      }
    }
  }
  
  NA_integer_
}

global_copy_baseline <- parse_copy_baseline_setting(global_copy_baseline_raw)

# -----------------------------
# Plan parser (block-style)
# -----------------------------
parse_plan_blocks <- function(plan_str) {
  # Returns a tibble with one row per task:
  # city, aoi_name, aoi_spec, copy_baseline_spec, infra, scenario, generate, download, ctcm, process
  plan_str <- trimws(plan_str)
  if (!nzchar(plan_str)) stop("--plan is empty")
  
  # Split blocks on ';' (assumes ';' not used inside AOI URLs)
  blocks <- strsplit(plan_str, ";", fixed = TRUE)[[1]] %>% trimws()
  blocks <- blocks[nzchar(blocks)]
  if (length(blocks) == 0) stop("No CITY@AOI blocks found in --plan")
  
  out <- list()
  block_id <- 0L
  
  for (b in blocks) {
    b <- trimws(b)
    block_id <- block_id + 1L
    
    # Expect: CITY@AOI|aoi_path=SPEC[|copy_baseline=SPEC]: <tasks>
    split_idx <- find_block_header_split(b)
    if (is.na(split_idx)) {
      stop("Bad block format. Expected CITY@AOI|aoi_path=...[:tasks]. Got:\n", b)
    }
    header <- trimws(substr(b, 1, split_idx - 1))
    body <- trimws(substr(b, split_idx + 1, nchar(b)))
    
    if (!nzchar(body)) stop("No tasks found under block header:\n", header)
    
    header_parts <- strsplit(header, "|", fixed = TRUE)[[1]] %>% trimws()
    header_parts <- header_parts[nzchar(header_parts)]
    if (length(header_parts) < 1) {
      stop("Bad block header. Expected CITY@AOI[|aoi_path=...][|copy_baseline=...]. Got:\n", b)
    }
    
    city_aoi <- header_parts[[1]]
    m_city <- regexec("^([^@\\s]+)@([^|\\s:]+)$", city_aoi, perl = TRUE)
    r_city <- regmatches(city_aoi, m_city)[[1]]
    if (length(r_city) == 0) {
      stop("Bad CITY@AOI in block header: ", city_aoi)
    }
    city <- trimws(r_city[2])
    aoi_name <- trimws(r_city[3])
    
    params <- list()
    for (p in header_parts[-1]) {
      if (!grepl("=", p, fixed = TRUE)) {
        stop("Bad block param (expected key=value): ", p, "\nIn block:\n", b)
      }
      key <- tolower(trimws(sub("=.*$", "", p)))
      val <- trimws(sub("^[^=]+=", "", p))
      params[[key]] <- strip_outer_quotes(val)
    }
    
    # aoi_path is optional. When omitted (or given as an empty string) fall back
    # to --default_aoi_path_template, i.e. the same behaviour as aoi_path=DEFAULT.
    aoi_spec <- if ("aoi_path" %in% names(params) && nzchar(params[["aoi_path"]])) {
      params[["aoi_path"]]
    } else {
      "DEFAULT"
    }
    copy_baseline_spec <- if ("copy_baseline" %in% names(params)) params[["copy_baseline"]] else NA_character_
    
    # Remove newlines to simplify comma splitting
    body_one_line <- gsub("[\r\n]+", " ", body)
    task_strs <- strsplit(body_one_line, ",", fixed = TRUE)[[1]] %>% trimws()
    task_strs <- task_strs[nzchar(task_strs)]
    if (length(task_strs) == 0) stop("No tasks parsed for ", city, "@", aoi_name)
    
    for (tk in task_strs) {
      # infra:scenario[flags]
      m2 <- regexec("^([^:]+):([^\\[]+)\\[([A-Za-z]+)\\]$", tk)
      r2 <- regmatches(tk, m2)[[1]]
      if (length(r2) == 0) {
        stop("Bad task format. Expected infra:scenario[flags]. Got: ", tk,
             "\nIn block: ", city, "@", aoi_name)
      }
      
      infra    <- trimws(r2[2])
      scenario <- trimws(r2[3])
      flags    <- tolower(r2[4])
      
      out[[length(out) + 1]] <- tibble::tibble(
        block_id = block_id,
        city     = city,
        aoi_name = aoi_name,
        aoi_spec = aoi_spec,
        copy_baseline_spec = copy_baseline_spec,
        infra    = infra,
        scenario = scenario,
        generate = grepl("g", flags, fixed = TRUE),
        download = grepl("d", flags, fixed = TRUE),
        ctcm     = grepl("c", flags, fixed = TRUE),
        process   = grepl("p", flags, fixed = TRUE)
      )
    }
  }
  
  dplyr::bind_rows(out)
}

tasks_df <- parse_plan_blocks(opts$plan) %>%
  mutate(
    aoi_path = purrr::pmap_chr(
      list(city, aoi_name, aoi_spec),
      ~ resolve_aoi_path(..1, ..2, ..3, default_template = default_aoi_path_template)
    )
  )

message("Run tasks:")
print(tasks_df)

# Group by CITY@AOI and keep plan order
groups <- tasks_df %>%
  arrange(block_id) %>%
  group_by(block_id, city, aoi_name, aoi_path) %>%
  group_split()

message("Group execution order:")
for (g in groups) message("  ", g$block_id[[1]], ": ", g$city[[1]], " @ ", g$aoi_name[[1]])


# -----------------------------
# Main loop: (city,aoi) -> tasks
# -----------------------------

# Collect (city @ aoi) -> missing OpenUrban vector sources, warned about at the end.
missing_openurban_vectors <- list()

for (g in groups) {
  
  city     <- g$city[[1]]
  aoi_name <- g$aoi_name[[1]]
  aoi_path <- g$aoi_path[[1]]
  
  message("\n============================================================")
  message("CITY: ", city)
  message("AOI : ", aoi_name)
  message("AOI PATH: ", aoi_path)
  message("============================================================\n")
  
  open_urban_aws_http <- paste0("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/OpenUrban/", city)
  
  # folder structure
  city_folder     <- file.path("city_projects", city, aoi_name)
  baseline_folder <- file.path(city_folder, "scenarios", "baseline", "baseline")

  # Persist the AOI used for this (city, aoi_name) at its canonical location
  # (city_projects/{CITY}/{AOI}/scenarios/baseline/baseline/aoi__baseline__baseline.geojson),
  # unless aoi_path already points there (e.g. aoi_path=DEFAULT).
  canonical_aoi_http <- paste0(aws_http, "/", baseline_folder, "/aoi__baseline__baseline.geojson")
  if (!identical(aoi_path, canonical_aoi_http)) {
    message("Saving AOI to s3://", bucket, "/", baseline_folder, "/aoi__baseline__baseline.geojson")
    aoi_to_save <- st_read(aoi_path, quiet = TRUE)
    write_s3(aoi_to_save, glue("{bucket}/{baseline_folder}/aoi__baseline__baseline.geojson"))
  }

  # optional baseline copy
  block_copy_baseline_raw <- unique(g$copy_baseline_spec)[[1]]
  copy_baseline_setting <- if (is.na(block_copy_baseline_raw) || !nzchar(trimws(block_copy_baseline_raw))) {
    global_copy_baseline
  } else {
    parse_copy_baseline_setting(block_copy_baseline_raw)
  }
  
  if (isTRUE(copy_baseline_setting$enabled)) {
    baseline_aoi_name <- copy_baseline_setting$aoi_name
    message("copy_baseline enabled for this block (source AOI: ", baseline_aoi_name, ")")
    
    # read tile grid from the BASELINE AOI you are copying from
    tile_grid <- st_read(
      paste0(
        aws_http, "/city_projects/", city, "/", baseline_aoi_name,
        "/scenarios/baseline/baseline/metadata/.qgis_data/unbuffered_tile_grid.geojson"
      ),
      quiet = TRUE
    )
    
    aoi <- st_read(aoi_path, quiet = TRUE) %>%
      st_transform(st_crs(tile_grid)) 
    
    tile_ids <- tile_grid %>% st_filter(aoi) %>% dplyr::pull(tile_name)
    
    from_base <- file.path("city_projects", city, baseline_aoi_name, "scenarios", "baseline", "baseline")
    to_base   <- file.path("city_projects", city, aoi_name,         "scenarios", "baseline", "baseline")
    
    ensure_s3_prefix(bucket, to_base)
    
    src_base <- sprintf("s3://%s/%s/", bucket, sub("^/+", "", from_base))
    dst_base <- sprintf("s3://%s/%s/", bucket, sub("^/+", "", to_base))
    
    # 1) Copy ONLY the metadata folder. Everything else at the baseline-folder
    #    root (the AOI geojson, combined/aggregate rasters like
    #    utci-1200-combined.tif, the data/ folder, etc.) is specific to the
    #    SOURCE AOI's extent and must not be carried over to a different AOI.
    #    Tiles are copied separately below, filtered to the new AOI.
    message("SYNC (metadata only) ", src_base, " -> ", dst_base)
    system2("aws", c(
      "s3", "sync",
      src_base, dst_base,
      "--exclude", "*",
      "--include", "metadata/*",
      "--only-show-errors"
    ))
    
    # 2) Copy only the tiles that (a) intersect the AOI AND (b) actually have a
    #    baseline folder in the source AOI. The AOI can intersect more tiles than
    #    were ever processed for the source AOI (e.g. urban_extent); creating
    #    folders for the rest leaves empty tile dirs that break save_baseline_layers.
    tile_ids <- unique(as.character(tile_ids))
    source_tiles <- list_tiles(src_base)
    missing_in_source <- setdiff(tile_ids, source_tiles)
    if (length(missing_in_source) > 0) {
      message("copy_baseline: skipping ", length(missing_in_source),
              " AOI tile(s) with no baseline data in '", baseline_aoi_name, "': ",
              paste(missing_in_source, collapse = ", "))
    }
    tile_ids <- intersect(tile_ids, source_tiles)
    if (length(tile_ids) == 0) {
      warning("copy_baseline: none of the AOI-intersecting tiles exist in source AOI '",
              baseline_aoi_name, "' — no tiles copied.", call. = FALSE)
    }
    for (t in tile_ids) {
      from_prefix <- file.path(from_base, t)
      to_prefix   <- file.path(to_base,   t)

      ensure_s3_prefix(bucket, to_prefix)
      
      src <- sprintf("s3://%s/%s/", bucket, sub("^/+", "", from_prefix))
      dst <- sprintf("s3://%s/%s/", bucket, sub("^/+", "", to_prefix))
      
      message("SYNC (tile) ", src, " -> ", dst)
      system2("aws", c(
        "s3", "sync",
        src, dst,
        "--only-show-errors"
      ))
    }
  }
  
  
  # tiles
  tiles_s3 <- list_tiles(paste0("s3://", bucket, "/", baseline_folder))
  if (length(tiles_s3) == 0) {
    warning("No tiles found for city ", city, " at ", baseline_folder, " — skipping group.")
    next
  }
  
  # grids
  buffered_tile_grid <- st_read(
    paste0(aws_http, "/", baseline_folder, "/metadata/.qgis_data/tile_grid.geojson"),
    quiet = TRUE
  ) %>%
    dplyr::filter(tile_name %in% tiles_s3)
  
  tile_grid <- st_read(
    paste0(aws_http, "/", baseline_folder, "/metadata/.qgis_data/unbuffered_tile_grid.geojson"),
    quiet = TRUE
  ) %>%
    dplyr::filter(tile_name %in% tiles_s3)
  
  utm <- st_crs(tile_grid)
  
  # AOI
  aoi <- st_read(aoi_path, quiet = TRUE) %>%
    st_transform(utm) 
  
  # Tiles intersecting AOI
  buffered_tile_grid_aoi <- buffered_tile_grid %>%
    st_filter(aoi)
  tile_grid_aoi <- tile_grid %>%
    st_filter(aoi)
  tiles_aoi <- tile_grid_aoi$tile_name
  
  # run each task requested for this (city,aoi)
  for (i in seq_len(nrow(g))) {
    
    infra    <- g$infra[[i]]
    scenario <- g$scenario[[i]]
    steps <- list(
      generate = g$generate[[i]],
      download = g$download[[i]],
      ctcm     = g$ctcm[[i]],
      process   = g$process[[i]]
    )
    
    message("Task: ", infra, ":", scenario,
            "  [g=", steps$generate,
            ", d=", steps$download,
            ", c=", steps$ctcm,
            ", p=", steps$process, "]")
    
    # ------------------ baseline ------------------
    if (infra == "baseline" && scenario == "baseline") {
      if (steps$generate) {
        source(here("tiling-scripts", "baseline-layers.R"))
        ou_missing <- save_baseline_layers(city = city,
                             aoi_name = aoi_name,
                             bucket = bucket,
                             aws_http = aws_http,
                             baseline_folder = baseline_folder,
                             aoi_path = aoi_path,
                             tiles_s3 = tiles_s3,
                             utm = utm)
        if (length(ou_missing) > 0) {
          missing_openurban_vectors[[paste0(city, " @ ", aoi_name)]] <- ou_missing
        }
        calc_baseline_metrics(city = city, 
                              aoi_name = aoi_name, 
                              tiles_aoi = tiles_aoi)
      }
      next
    }
    
    # ------------------ trees ------------------
    if (infra == "trees") {
      
      scenario_folder <- file.path(city_folder, "scenarios", infra, scenario)
      
      source(here("tiling-scripts", "trees-functions.R"))
      
      if (steps$generate) generate_tree_scenario(city = city,
                                                 tiles_aoi = tiles_aoi,
                                                 tiles_s3 = tiles_s3,
                                                 bucket = bucket,
                                                 aws_http = aws_http,
                                                 baseline_folder = baseline_folder,
                                                 scenario_folder = scenario_folder,
                                                 city_folder = city_folder,
                                                 aoi = aoi,
                                                 utm,
                                                 open_urban_aws_http = open_urban_aws_http,
                                                 min_dist = 5)
      
      if (steps$download) {
        download_tree_data(
          city            = city,
          infra           = infra,
          scenario        = scenario,
          baseline_folder = baseline_folder,
          scenario_folder = scenario_folder,
          tiles           = tiles_aoi
        )
      }
      
      if (steps$ctcm) {
        run_tree_CTCM(city, infra, scenario, aoi_name, aoi)
      }
      
      if (steps$process) {
        upload_tcm_layers(city, infra, scenario, aoi_name)
        process_tcm_layers(baseline_folder, infra, scenario, scenario_folder)
        calc_street_tree_metrics(city, aoi_name, tiles_aoi, infra, scenario)
      }
      
      next
    }
    
    # ------------------ cool roofs ------------------
    if (infra == "cool-roofs") {
      
      country <- strsplit(city, "-")[[1]][1]
      
      scenario_folder <- file.path(city_folder, "scenarios", infra, scenario)
      
      source(here("tiling-scripts", "cool-roofs-functions.R"))
      
      if (steps$generate) update_albedo(city = city,
                                        aoi = aoi,
                                        aoi_name = aoi_name,
                                        bucket = bucket,
                                        aws_http = aws_http,
                                        city_folder = city_folder,
                                        baseline_folder = baseline_folder,
                                        infra = "cool-roofs",
                                        tiles_aoi = tiles_aoi,
                                        buffered_tile_grid = buffered_tile_grid,
                                        area_threshold = 2000)
      
      if (steps$download) {
        download_cool_roof_data(
          city            = city,
          aoi_name        = aoi_name,
          scenario        = scenario,
          baseline_folder = baseline_folder,
          tiles           = tiles_aoi
        )
      }
      
      if (steps$ctcm) {
        run_cool_roof_CTCM(city, infra, scenario, aoi_name = aoi_name, aoi)
      }
      
      if (steps$process) {
        upload_tcm_layers(city, infra, scenario, aoi_name)
        process_tcm_layers(baseline_folder, infra, scenario, scenario_folder)
        calc_cool_roofs_metrics(city, aoi_name, tiles_aoi, infra, scenario)
      }
      
      next
    }
    
    # ------------------ shade structures ------------------
    if (infra == "shade-structures") {
      
      scenario_folder <- file.path(city_folder, "scenarios", infra, scenario)
      
      source(here("tiling-scripts", "park-shade-functions.R"))
      source(here("scenario-generation", "park-shade-structures", "shade-generating-functions.R"))
      
      if (steps$generate) run_shade_scenario(bucket, 
                                             aws_http, 
                                             open_urban_aws_http,
                                             baseline_folder, 
                                             scenario_folder,
                                             city, aoi, 
                                             buffered_tile_grid, tile_grid)
      
      scenario_tiles <- list_tiles(paste0("s3://", bucket, "/", scenario_folder))
      
      if (steps$download) {
        download_shade_data(
          city, infra, scenario,
          baseline_folder, scenario_folder,
          tiles = scenario_tiles,
          transmissivity = 3
        )
      }
      
      if (steps$ctcm) {
        run_shade_structures_CTCM(city, infra, scenario, aoi_name = aoi_name, aoi, 
                                  transmissivity = 3)
        
        # Rerun for transmissivity 0
        download_shade_data(
          city, infra, scenario,
          baseline_folder, scenario_folder,
          tiles = scenario_tiles,
          transmissivity = 0
        )
        
        run_shade_structures_CTCM(city, infra, scenario, aoi_name, aoi, 
                                  transmissivity = 0)
      }
      
      if (steps$process) {

        upload_tcm_layers(city, infra, scenario, aoi_name, transmissivity = 0)
        upload_tcm_layers(city, infra, scenario, aoi_name, transmissivity = 3)
        
        shade_structure_post_processing(baseline_folder, 
                                        scenario_folder, 
                                        infra,
                                        scenario)
        
        calc_shade_structures_metrics(city, aoi_name, tiles_aoi, infra, scenario)
      }
      
      next
    }
    
    # ------------------ cool roofs / trees combo ------------------
    if (infra %in% c("cool-roofs_trees", "trees_cool-roofs")) {
      
      infra <- "cool-roofs_trees"
      
      scenario_folder <- file.path(city_folder, "scenarios", infra, scenario)
      
      source(here("tiling-scripts", "combo-functions.R"))
      
      if (steps$generate) cool_roof_tree_combo(city = city,
                                               aoi_name = aoi_name,
                                               aws_http = aws_http,
                                               city_folder = city_folder,
                                               baseline_folder = baseline_folder,
                                               infra = infra,
                                               scenario = scenario,
                                               tiles_aoi = tiles_aoi,
                                               buffered_tile_grid = buffered_tile_grid)
      
      if (steps$download) {
        downlaod_cool_roof_tree_data(
          city            = city,
          aoi_name        = aoi_name,
          scenario        = scenario,
          baseline_folder = baseline_folder,
          tiles           = tiles_aoi
        )
      }
      
      if (steps$ctcm) {
        run_cool_roof_tree_CTCM(city, infra, scenario, aoi_name, aoi)
      }
      
      if (steps$process) {
        
        upload_tcm_layers(city, infra, scenario, aoi_name)
        process_tcm_layers(baseline_folder, infra, scenario, scenario_folder)
        calc_cool_roofs_trees_metrics(city, aoi_name, tiles_aoi, infra, scenario)
      }
      
      next
    }
    
    stop("Unknown infra in plan: ", infra)
  }
  
  message("\nFinished group: ", city, " @ ", aoi_name)
}

message("\nAll groups complete.")

# -----------------------------
# Final warning: missing OpenUrban vector inputs
# -----------------------------
if (length(missing_openurban_vectors) > 0) {
  lines <- unlist(lapply(names(missing_openurban_vectors), function(k) {
    c(paste0("  ", k, ":"),
      paste0("    - s3://wri-cities-tcm/", missing_openurban_vectors[[k]]))
  }))
  warning(
    "OpenUrban vector files do not exist for the following city/AOI and could not be copied:\n",
    paste(lines, collapse = "\n"),
    "\nBaseline layers were still processed, but generating scenarios is NOT possible ",
    "without these files (parks polygons and/or building polygons).",
    call. = FALSE, immediate. = TRUE
  )
}

# Optional: terminate instance when finished
if (Sys.getenv("EC2_TERMINATE_ON_COMPLETE") == "true") {
  message("Terminating EC2 instance...")
  system("sudo shutdown -h now")
}
