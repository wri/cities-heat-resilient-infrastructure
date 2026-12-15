library(terra)
library(tidyverse)
library(sf)
library(here)
library(glue)
library(geoarrow)
library(sfarrow)

source(here("tiling-scripts", "utils.R"))

aws_http <- "https://wri-cities-tcm.s3.us-east-1.amazonaws.com"

# ── helpers ───────────────────────────────────────────────────────────────────

# Unbuffered tile footprints for the AOI
load_tile_cells <- function(baseline_folder) {
  st_read(glue("{aws_http}/{baseline_folder}/metadata/.qgis_data/unbuffered_tile_grid.geojson"), quiet = TRUE)
}

# A few layers hold the same band twice (from a duplicated results folder); use
# one band, and stop if the bands ever disagree
read_layer <- function(path) {
  r <- rast_retry(path)
  if (nlyr(r) == 1) return(r)
  for (i in 2:nlyr(r)) {
    if (!isTRUE(all.equal(values(r[[1]]), values(r[[i]]), check.attributes = FALSE))) {
      stop("Layer has bands that differ: ", path)
    }
  }
  r[[1]]
}

# Reflectivity layers are stored on a 0-100 scale, except in a few older areas that
# still hold 0-1 albedo; metrics are always reported on the 0-100 scale
as_reflectivity <- function(x) {
  if (global(x, "max", na.rm = TRUE)[1, 1] <= 1.5) x * 100 else x
}

# Merge tiles so that each tile's own footprint takes precedence. Many
# ccl_layers are stored with a buffer, and a plain merge lets one tile's (less
# reliable) buffer overwrite its neighbour's interior. Buffers are still used to
# fill parts of the AOI that no tile footprint covers.
# Model output (UTCI, UTCI categories, shade) is only used inside each tile's own
# square: border pixels from a neighbouring tile never fill gaps (a tile that was not
# run stays blank). Input layers (land cover, buildings, ...) may use the borders to
# fill gaps. `fill_buffer` is chosen from the layer name unless given.
is_model_output <- function(paths) any(grepl("/(utci|utci-cat|shade)-[0-9]{4}__", paths))

load_tiles <- function(paths, cells, fill_buffer = !is_model_output(paths)) {
  full <- lapply(paths, read_layer)
  own <- map2(full, paths, function(r, p) {
    cell <- cells[cells$tile_name == str_extract(p, "tile_\\d+"), ]
    stopifnot(nrow(cell) == 1)
    crop(r, ext(vect(st_transform(cell, crs(r)))))
  })
  combine <- function(x) if (length(x) == 1) x[[1]] else merge_retry(x)
  buffered <- any(map2_lgl(full, own, ~ ncell(.x) > ncell(.y)))
  if (!buffered || !fill_buffer) return(combine(own))
  mosaic(combine(own), combine(full), fun = "first")
}

# Scenario albedo. Overlapping tiles do not always agree about which roofs were
# changed (a few tiles were never updated), so a changed value from any tile
# wins over an unchanged one, with the tile's own footprint taking precedence.
load_scenario_reflectivity <- function(tiles, scenario_folder, baseline_folder, infra, scenario, cells) {
  base_paths <- glue("{aws_http}/{baseline_folder}/{tiles}/ccl_layers/reflectivity__baseline__baseline.tif")
  changed <- map2(tiles, base_paths, function(t, base_path) {
    scen <- read_layer(glue("{aws_http}/{scenario_folder}/{t}/ccl_layers/reflectivity__{infra}__{scenario}.tif"))
    ifel(abs(scen - read_layer(base_path)) > 0.001, scen, NA)
  })
  own <- map2(changed, tiles, function(r, t) crop(r, ext(vect(st_transform(cells[cells$tile_name == t, ], crs(r))))))
  combine <- function(x) if (length(x) == 1) x[[1]] else merge_retry(x)
  base <- load_tiles(base_paths, cells)
  merged <- mosaic(combine(own), combine(changed), fun = "first")
  cover(extend(merged, base) |> crop(base), base)
}

# Distance to the nearest shade, read from the saved shade-distance layers, which
# are calculated once across all tiles where the layers are made
# (write_shade_distance in shade-distance-functions.R). Scenario tiles are laid
# over the baseline where the scenario was run.
shade_distance_rast <- function(time, baseline_folder, infra = NULL, scenario = NULL,
                                scenario_folder = NULL, cells) {
  base_tiles <- list_tiles(glue("s3://wri-cities-tcm/{baseline_folder}"))
  base <- load_tiles(glue("{aws_http}/{baseline_folder}/{base_tiles}/ccl_layers/shade-distance-{time}__baseline__baseline.tif"), cells)
  if (is.null(scenario_folder)) return(base)
  sc_tiles <- intersect(list_tiles(glue("s3://wri-cities-tcm/{scenario_folder}")), base_tiles)
  sc <- load_tiles(glue("{aws_http}/{scenario_folder}/{sc_tiles}/ccl_layers/shade-distance-{time}__{infra}__{scenario}.tif"), cells)
  mosaic(sc, base, fun = "first")
}

read_met <- function(scenario_folder, file) {
  urls <- glue("{aws_http}/{scenario_folder}/metadata/{c('met_files/', '')}{file}")
  for (url in urls) {
    met <- tryCatch(suppressWarnings(read_csv(url, skip = 2, show_col_types = FALSE)),
                    error = function(e) NULL)
    if (!is.null(met)) return(met)
  }
  stop("Met file not found: ", paste(urls, collapse = " or "))
}

# Clip polygons to the AOI; features that only touch the boundary are dropped
clip_to_aoi <- function(x, aoi) {
  x <- st_make_valid(st_transform(x, st_crs(aoi)))
  boundary <- st_sf(geometry = st_union(st_make_valid(st_geometry(aoi))))
  out <- suppressWarnings(st_intersection(x, boundary))
  out[as.numeric(st_area(out)) > 0, ]
}

# One record per building (taken from the tile that contains it, where albedo
# coverage is complete). Buildings are kept whole: every building that
# intersects the AOI counts in full, with the area stored in the building file.
load_cool_roof_buildings <- function(tiles_aoi, scenario_folder, infra, scenario, aoi, cells) {
  b <- map_df(tiles_aoi, function(t) {
    st_read(glue("{aws_http}/{scenario_folder}/{t}/ccl_layers/buildings__{infra}__{scenario}.geojson"), quiet = TRUE) |>
      mutate(source_tile = t)
  })
  b <- st_make_valid(st_transform(b, st_crs(aoi)))
  cells <- st_transform(cells, st_crs(aoi))
  home <- st_intersects(suppressWarnings(st_point_on_surface(st_geometry(b))), cells)
  b$in_home_tile <- map2_lgl(home, b$source_tile, ~ .y %in% cells$tile_name[.x])
  b <- b |> arrange(desc(in_home_tile)) |> distinct(id, .keep_all = TRUE)
  b[lengths(st_intersects(b, st_union(st_make_valid(st_geometry(aoi))))) > 0, ]
}

count_new_trees <- function(city, aoi_name, scenario_folder, infra, scenario, aoi) {
  pts <- st_read(glue("{aws_http}/{scenario_folder}/new-tree-points__{infra}__{scenario}.geojson"), quiet = TRUE) |>
    st_transform(st_crs(aoi))
  nrow(st_filter(pts, aoi))
}

# Categories 8, 9, 10 = high risk UTCI. Area-weighted percentage.
calc_binary_hot_area_pct <- function(cat_rast, area_mask_rast = NULL, area_mask_vect = NULL) {
  hot_rast <- ifel(is.na(cat_rast), NA, ifel(cat_rast %in% c(8, 9, 10), 1, 0))
  px_area  <- cellSize(hot_rast)
  
  if (!is.null(area_mask_vect)) {
    hot_masked     <- mask(hot_rast, area_mask_vect)
    px_area_masked <- mask(px_area,  area_mask_vect)
  } else if (!is.null(area_mask_rast)) {
    hot_masked     <- mask(hot_rast, area_mask_rast, maskvalues = 0)
    mask_binary    <- ifel(area_mask_rast != 0, 1, NA)
    px_area_masked <- mask(px_area, mask_binary)
  } else {
    hot_masked     <- hot_rast
    px_area_masked <- px_area
  }
  
  # pixels without a UTCI value do not count towards the area being assessed
  px_area_masked <- mask(px_area_masked, hot_masked)
  
  global(px_area_masked * hot_masked, "sum", na.rm = TRUE)[1, 1] /
    global(px_area_masked,            "sum", na.rm = TRUE)[1, 1] * 100
}

mean_utci_masked <- function(utci_rast, mask_rast = NULL) {
  if (!is.null(mask_rast)) utci_rast <- mask(utci_rast, mask_rast, maskvalues = c(0, NA))
  mean(values(subst(utci_rast, 0, NA)), na.rm = TRUE)
}

shade_pct_masked <- function(shade_rast, mask_rast = NULL) {
  if (!is.null(mask_rast)) shade_rast <- mask(shade_rast, mask_rast, maskvalues = c(0, NA))
  mean(values(shade_rast), na.rm = TRUE) * 100
}

shade_dist_masked <- function(dist_rast, mask_rast = NULL) {
  if (!is.null(mask_rast)) dist_rast <- mask(dist_rast, mask_rast, maskvalues = c(0, NA))
  mean(values(dist_rast), na.rm = TRUE)
}

# Returns list(pct, max, mean) for UTCI-decreasing pixels only.
impact_stats <- function(diff_rast) {
  negative_rast <- ifel(diff_rast >= 0, NA, diff_rast)
  list(
    pct  = global(diff_rast < 0,  "mean", na.rm = TRUE)[1, 1] * 100,
    max  = global(negative_rast, "min",  na.rm = TRUE)[1, 1],
    mean = global(negative_rast, "mean", na.rm = TRUE)[1, 1]
  )
}

load_tree_achievable <- function(city, open_urban_aws_http) {
  op_path  <- glue("{open_urban_aws_http}/opportunity-layers/opportunity__stats.parquet")
  csv_path <- glue("{open_urban_aws_http}/scenarios/street-trees/{city}-street-tree-pct-1km-grid.csv")
  
  target_coverage <- NA_real_
  
  op_data <- tryCatch(st_read_parquet(op_path), error = function(...) NULL)
  if (!is.null(op_data) && "street_tree_pct_existing" %in% names(op_data)) {
    target_coverage <- quantile(op_data$street_tree_pct_existing, 0.9, names = FALSE, na.rm = TRUE) / 100
  }
  
  if (!is.finite(target_coverage)) {
    csv_data <- tryCatch(read_csv(csv_path, show_col_types = FALSE), error = function(...) NULL)
    if (!is.null(csv_data) && "pct-tree" %in% names(csv_data)) {
      target_coverage <- quantile(csv_data$`pct-tree`, 0.9, names = FALSE, na.rm = TRUE)
    }
  }
  
  if (!is.finite(target_coverage)) stop("Opportunity layers must be generated")
  target_coverage
}

load_baseline_tree_points <- function(tiles_aoi, baseline_folder, aoi, cells) {
  map(tiles_aoi, function(t) {
    pts <- st_read(glue("{aws_http}/{baseline_folder}/{t}/ccl_layers/tree-points__baseline__baseline.geojson"),
                   quiet = TRUE)
    # keep only trees inside this tile's own footprint (half-open, so none repeat)
    box <- st_bbox(st_transform(cells[cells$tile_name == t, ], st_crs(pts)))
    xy <- st_coordinates(pts)
    pts[xy[, 1] >= box["xmin"] & xy[, 1] < box["xmax"] & xy[, 2] >= box["ymin"] & xy[, 2] < box["ymax"], ]
  }) |> bind_rows() |> st_transform(st_crs(aoi)) |> st_filter(aoi)
}

achievable_reflectivity_rast <- function(city, baseline_refl, buildings, baseline_folder, tiles_aoi, cells) {
  if (str_detect(city, "USA")) {
    lulc <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/raster_files/cif_open_urban.tif"), cells) |>
      crop(baseline_refl)
    # OpenUrban: 600, 601, 611, 620, 621 are low-slope roofs; 602, 610, 612, 622 are
    # high-slope (same split as update_albedo in cool-roofs-functions.R)
    rcl  <- matrix(c(600, 1, 601, 1, 611, 1, 620, 1, 621, 1,
                     602, 2, 610, 2, 612, 2, 622, 2),
                   ncol = 2, byrow = TRUE)
    lulc_rc       <- classify(lulc, rcl, others = 0)
    buildings_low  <- lulc_rc == 1
    buildings_high <- lulc_rc == 2
    refl_low  <- quantile(values(mask(baseline_refl, buildings_low, maskvalues = c(0, NA))),  0.9, na.rm = TRUE)
    refl_high <- quantile(values(mask(baseline_refl, buildings_high, maskvalues = c(0, NA))), 0.9, na.rm = TRUE)
    rast <- ifel(buildings_low & baseline_refl < refl_low, refl_low, baseline_refl)
    rast <- ifel(buildings_high & baseline_refl < refl_high, refl_high, rast)
    list(rast = rast, target = NA_real_, target_low = refl_low, target_high = refl_high)
  } else {
    refl_target <- quantile(values(mask(baseline_refl, buildings)), 0.9, na.rm = TRUE)
    rast <- ifel(buildings & baseline_refl < refl_target, refl_target, baseline_refl)
    list(rast = rast, target = refl_target, target_low = NA_real_, target_high = NA_real_)
  }
}


# ── baseline ──────────────────────────────────────────────────────────────────

calc_baseline_metrics <- function(city, aoi_name, tiles_aoi, bucket_prefix = "city_projects") {
  
  baseline_folder <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline")
  cells <- load_tile_cells(glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline"))
  
  met_data <- read_met(baseline_folder, "met_era5_hottest_days.csv")
  date <- met_data |> slice(1) |> mutate(date = glue("{Year}_{Month}_{Day}")) |> pull(date)
  
  aoi <- st_read(glue("{aws_http}/{baseline_folder}/aoi__baseline__baseline.geojson"))
  
  ped_area_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/pedestrian-areas__baseline__baseline.tif"), cells)
  aoi <- aoi |> st_transform(st_crs(ped_area_rast))
  ped_area_rast <- ped_area_rast |> crop(aoi) |> mask(aoi)
  
  px_area         <- cellSize(ped_area_rast)
  pedestrian_area <- global(px_area * ped_area_rast, "sum", na.rm = TRUE)[1, 1]
  
  nonbuild_area_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/non-building-areas__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
  nonbuilding_area <- global(px_area * nonbuild_area_rast, "sum", na.rm = TRUE)[1, 1]
  
  park_area <- tryCatch({
    parks <- st_read(
      glue("{aws_http}/{bucket_prefix}/{city}/{aoi_name}/scenarios/shade-structures/all-parks/parks__shade-structures__all-parks.geojson"),
      quiet = TRUE
    )
    sum(as.numeric(st_area(clip_to_aoi(parks, aoi))))
  }, error = function(...) NA_real_)
  
  # Use 1200 raster as crop template (all timestamps share the same extent)
  template_rast  <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-1200__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
  ped_crop       <- ped_area_rast     |> crop(template_rast)
  nonbuild_crop  <- nonbuild_area_rast |> crop(template_rast)
  
  results <- tibble()
  
  for (time in c("1200", "1500", "1800")) {
    
    baseline_shade_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/shade-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi) > 0
    
    baseline_utci_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    baseline_shade_dist_rast <- shade_distance_rast(time, baseline_folder, cells = cells) |>
      crop(aoi) |> crop(template_rast) |> mask(aoi) |> mask(template_rast)
    
    baseline_utci_cat_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-cat-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    metrics <- tibble(
      indicators_id = c(
        glue("mean_utci_{time}_baseline_aoi"),
        glue("pct_shade_cover_{time}_baseline_aoi"),
        glue("mean_distance_shade_cover_{time}_baseline_aoi"),
        glue("pct_high_risk_utci_{time}_baseline_aoi"),
        
        glue("mean_utci_{time}_baseline_pedestrian_area"),
        glue("pct_shade_cover_{time}_baseline_pedestrian_area"),
        glue("mean_distance_shade_cover_{time}_baseline_pedestrian_area"),
        glue("pct_high_risk_utci_{time}_baseline_pedestrian_area"),
        
        glue("mean_utci_{time}_baseline_nonbuilding_area"),
        glue("pct_shade_cover_{time}_baseline_nonbuilding_area"),
        glue("mean_distance_shade_cover_{time}_baseline_nonbuilding_area"),
        glue("pct_high_risk_utci_{time}_baseline_nonbuilding_area")
      ),
      value = c(
        mean_utci_masked(baseline_utci_rast),
        shade_pct_masked(baseline_shade_rast),
        shade_dist_masked(baseline_shade_dist_rast),
        calc_binary_hot_area_pct(baseline_utci_cat_rast, area_mask_vect = aoi),
        
        mean_utci_masked(baseline_utci_rast, ped_crop),
        shade_pct_masked(baseline_shade_rast, ped_crop),
        shade_dist_masked(baseline_shade_dist_rast, ped_crop),
        calc_binary_hot_area_pct(baseline_utci_cat_rast, area_mask_rast = ped_crop),
        
        mean_utci_masked(baseline_utci_rast, nonbuild_crop),
        shade_pct_masked(baseline_shade_rast, nonbuild_crop),
        shade_dist_masked(baseline_shade_dist_rast, nonbuild_crop),
        calc_binary_hot_area_pct(baseline_utci_cat_rast, area_mask_rast = nonbuild_crop)
      )
    )
    
    results <- bind_rows(results, metrics)
  }
  
  # Tree cover raster (use template_rast for crop)
  baseline_tree_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/tree-cover__baseline__baseline.tif"), cells) |> subst(from = NA, 0) |> crop(template_rast) |> mask(aoi)
  
  baseline_tree_pct_aoi       <- mean(values(baseline_tree_rast, na.rm = TRUE))
  baseline_tree_pct_pedestrian <- mean(values(mask(baseline_tree_rast, ped_crop, maskvalues = c(0, NA)), na.rm = TRUE))
  
  baseline_tree_points <- load_baseline_tree_points(tiles_aoi, baseline_folder, aoi, cells)
  pedestrian_vals <- terra::extract(ped_crop, vect(baseline_tree_points))
  baseline_tree_points$pedestrian <- pedestrian_vals[[2]]
  
  tree_metrics <- tibble(
    indicators_id = c(
      "pct_tree_cover_baseline_aoi",
      "pct_tree_cover_baseline_pedestrian_area",
      "n_tree_baseline_aoi",
      "n_tree_baseline_pedestrian_area",
      "area_pedestrian",
      "area_nonbuilding",
      "area_parks"
    ),
    value = c(
      baseline_tree_pct_aoi * 100,
      baseline_tree_pct_pedestrian * 100,
      nrow(baseline_tree_points),
      nrow(baseline_tree_points |> filter(pedestrian == 1)),
      pedestrian_area,
      nonbuilding_area,
      park_area
    )
  )
  
  # Save results
  ensure_s3_prefix("wri-cities-tcm", glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics"))
  
  bind_rows(results, tree_metrics) |>
    mutate(
      application_id       = "ccl",
      cities_id            = city,
      areas_of_interest_id = str_replace(aoi_name, "-", "_"),
      interventions_id     = "baseline",
      scenarios_id         = "baseline__baseline",
      date                 = date,
      value                = round(value, 2)
    ) |>
    write_s3(glue("wri-cities-tcm/{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics/metrics__baseline__baseline.csv"))
}


# ── street trees ──────────────────────────────────────────────────────────────

calc_street_tree_metrics <- function(city, aoi_name, tiles_aoi, infra, scenario, bucket_prefix = "city_projects") {
  
  baseline_folder     <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline")
  cells <- load_tile_cells(glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline"))
  scenario_folder     <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/{infra}/{scenario}")
  open_urban_aws_http <- glue("{aws_http}/OpenUrban/{city}")
  
  met_data <- read_met(baseline_folder, "met_era5_hottest_days.csv")
  date <- met_data |> slice(1) |> mutate(date = glue("{Year}_{Month}_{Day}")) |> pull(date)
  
  # baseline_mean_air_temp_1500 comes from the baseline met file.
  # Trees do not have a reduced_temps.csv, so scenario air temp = baseline.
  baseline_mean_air_temp_1500 <- met_data |> filter(Hour == 15) |> pull(Temperature)
  # scenario_mean_air_temp_1500 <- baseline_mean_air_temp_1500
  # change_mean_air_temp_1500   <- 0
  
  aoi <- st_read(glue("{aws_http}/{baseline_folder}/aoi__baseline__baseline.geojson"))
  
  ped_area_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/pedestrian-areas__baseline__baseline.tif"), cells)
  aoi <- aoi |> st_transform(st_crs(ped_area_rast))
  ped_area_rast <- ped_area_rast |> crop(aoi) |> mask(aoi)
  
  px_area         <- cellSize(ped_area_rast)
  pedestrian_area <- global(px_area * ped_area_rast, "sum", na.rm = TRUE)[1, 1]
  
  nonbuild_area_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/non-building-areas__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
  
  template_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-1200__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
  ped_crop      <- ped_area_rast     |> crop(template_rast)
  nonbuild_crop <- nonbuild_area_rast |> crop(template_rast)
  
  results <- tibble()
  
  for (time in c("1200", "1500", "1800")) {
    
    baseline_shade_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/shade-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi) > 0
    
    scenario_shade_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/shade-{time}__{infra}__{scenario}.tif"), cells) |> crop(aoi) |> mask(aoi) > 0
    
    baseline_utci_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    scenario_utci_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-{time}__{infra}__{scenario}.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    baseline_shade_dist_rast <- shade_distance_rast(time, baseline_folder, cells = cells) |>
      crop(aoi) |> crop(template_rast) |> mask(aoi) |> mask(template_rast)
    
    scenario_shade_dist_rast <- shade_distance_rast(time, baseline_folder, infra, scenario, scenario_folder, cells = cells) |>
      crop(aoi) |> crop(template_rast) |> mask(aoi) |> mask(template_rast)
    
    utci_diff_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-{time}__{infra}__{scenario}__vs-baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    imp <- impact_stats(utci_diff_rast)
    
    baseline_utci_cat_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-cat-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> crop(aoi) |> mask(aoi)
    
    scenario_utci_cat_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-cat-{time}__{infra}__{scenario}.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    # AOI metrics
    mean_utci_bl_aoi  <- mean_utci_masked(baseline_utci_rast)
    mean_utci_sc_aoi  <- mean_utci_masked(scenario_utci_rast)
    
    # Pedestrian metrics
    mean_utci_bl_ped  <- mean_utci_masked(baseline_utci_rast, ped_crop)
    mean_utci_sc_ped  <- mean_utci_masked(scenario_utci_rast, ped_crop)
    
    # Non-building metrics
    mean_utci_bl_nb   <- mean_utci_masked(baseline_utci_rast, nonbuild_crop)
    mean_utci_sc_nb   <- mean_utci_masked(scenario_utci_rast, nonbuild_crop)
    
    metrics <- tibble(
      indicators_id = c(
        glue("mean_utci_{time}_baseline_aoi"),
        glue("mean_utci_{time}_scenario_aoi"),
        glue("mean_utci_{time}_change_aoi"),
        glue("pct_shade_cover_{time}_baseline_aoi"),
        glue("pct_shade_cover_{time}_scenario_aoi"),
        glue("pct_shade_cover_{time}_change_aoi"),
        glue("mean_distance_shade_cover_{time}_baseline_aoi"),
        glue("mean_distance_shade_cover_{time}_scenario_aoi"),
        glue("mean_distance_shade_cover_{time}_change_aoi"),
        
        glue("mean_utci_{time}_baseline_pedestrian_area"),
        glue("mean_utci_{time}_scenario_pedestrian_area"),
        glue("mean_utci_{time}_change_pedestrian_area"),
        glue("pct_shade_cover_{time}_baseline_pedestrian_area"),
        glue("pct_shade_cover_{time}_scenario_pedestrian_area"),
        glue("pct_shade_cover_{time}_change_pedestrian_area"),
        glue("mean_distance_shade_cover_{time}_baseline_pedestrian_area"),
        glue("mean_distance_shade_cover_{time}_scenario_pedestrian_area"),
        glue("mean_distance_shade_cover_{time}_change_pedestrian_area"),
        glue("pct_high_risk_utci_{time}_baseline_pedestrian_area"),
        glue("pct_high_risk_utci_{time}_scenario_pedestrian_area"),
        glue("pct_high_risk_utci_{time}_change_pedestrian_area"),
        
        glue("mean_utci_{time}_baseline_nonbuilding_area"),
        glue("mean_utci_{time}_scenario_nonbuilding_area"),
        glue("mean_utci_{time}_change_nonbuilding_area"),
        glue("pct_shade_cover_{time}_baseline_nonbuilding_area"),
        glue("pct_shade_cover_{time}_scenario_nonbuilding_area"),
        glue("pct_shade_cover_{time}_change_nonbuilding_area"),
        glue("mean_distance_shade_cover_{time}_baseline_nonbuilding_area"),
        glue("mean_distance_shade_cover_{time}_scenario_nonbuilding_area"),
        glue("mean_distance_shade_cover_{time}_change_nonbuilding_area"),
        
        glue("max_utci_{time}_change_impact_area"),
        glue("mean_utci_{time}_change_impact_area"),
        glue("pct_utci_impact_{time}_aoi")
      ),
      value = c(
        mean_utci_bl_aoi,
        mean_utci_sc_aoi,
        mean_utci_sc_aoi - mean_utci_bl_aoi,
        shade_pct_masked(baseline_shade_rast),
        shade_pct_masked(scenario_shade_rast),
        shade_pct_masked(scenario_shade_rast) - shade_pct_masked(baseline_shade_rast),
        shade_dist_masked(baseline_shade_dist_rast),
        shade_dist_masked(scenario_shade_dist_rast),
        shade_dist_masked(scenario_shade_dist_rast) - shade_dist_masked(baseline_shade_dist_rast),
        
        mean_utci_bl_ped,
        mean_utci_sc_ped,
        mean_utci_sc_ped - mean_utci_bl_ped,
        shade_pct_masked(baseline_shade_rast, ped_crop),
        shade_pct_masked(scenario_shade_rast, ped_crop),
        shade_pct_masked(scenario_shade_rast, ped_crop) - shade_pct_masked(baseline_shade_rast, ped_crop),
        shade_dist_masked(baseline_shade_dist_rast, ped_crop),
        shade_dist_masked(scenario_shade_dist_rast, ped_crop),
        shade_dist_masked(scenario_shade_dist_rast, ped_crop) - shade_dist_masked(baseline_shade_dist_rast, ped_crop),
        calc_binary_hot_area_pct(baseline_utci_cat_rast, area_mask_rast = ped_crop),
        calc_binary_hot_area_pct(scenario_utci_cat_rast, area_mask_rast = ped_crop),
        calc_binary_hot_area_pct(scenario_utci_cat_rast, area_mask_rast = ped_crop) -
          calc_binary_hot_area_pct(baseline_utci_cat_rast, area_mask_rast = ped_crop),
        
        mean_utci_bl_nb,
        mean_utci_sc_nb,
        mean_utci_sc_nb - mean_utci_bl_nb,
        shade_pct_masked(baseline_shade_rast, nonbuild_crop),
        shade_pct_masked(scenario_shade_rast, nonbuild_crop),
        shade_pct_masked(scenario_shade_rast, nonbuild_crop) - shade_pct_masked(baseline_shade_rast, nonbuild_crop),
        shade_dist_masked(baseline_shade_dist_rast, nonbuild_crop),
        shade_dist_masked(scenario_shade_dist_rast, nonbuild_crop),
        shade_dist_masked(scenario_shade_dist_rast, nonbuild_crop) - shade_dist_masked(baseline_shade_dist_rast, nonbuild_crop),
        
        imp$max,
        imp$mean,
        imp$pct
      )
    )
    
    results <- bind_rows(results, metrics)
  }
  
  # Trees
  baseline_tree_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/tree-cover__baseline__baseline.tif"), cells) |> subst(from = NA, 0) |> crop(template_rast) |> mask(aoi)
  
  scenario_tree_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/tree-cover__{infra}__{scenario}.tif"), cells) |> subst(from = NA, 0) |> crop(template_rast) |> mask(aoi)
  
  tree_cover_bl_aoi  <- mean(values(baseline_tree_rast, na.rm = TRUE))
  tree_cover_sc_aoi  <- mean(values(scenario_tree_rast, na.rm = TRUE))
  tree_cover_bl_ped  <- mean(values(mask(baseline_tree_rast, ped_crop, maskvalues = c(0, NA)), na.rm = TRUE))
  tree_cover_sc_ped  <- mean(values(mask(scenario_tree_rast, ped_crop, maskvalues = c(0, NA)), na.rm = TRUE))
  
  baseline_tree_points <- load_baseline_tree_points(tiles_aoi, baseline_folder, aoi, cells)
  pedestrian_vals <- terra::extract(ped_crop, vect(baseline_tree_points))
  baseline_tree_points$pedestrian <- pedestrian_vals[[2]]
  tree_n_baseline_pedestrian <- nrow(baseline_tree_points |> filter(pedestrian == 1))
  
  tree_n_scenario_pedestrian <- count_new_trees(city, aoi_name, scenario_folder, infra, scenario, aoi)
  
  target_coverage            <- load_tree_achievable(city, open_urban_aws_http)
  tree_cover_achievable_ped  <- target_coverage * 100
  
  tree_metrics <- tibble(
    indicators_id = c(
      "pct_tree_cover_baseline_aoi",
      "pct_tree_cover_scenario_aoi",
      "pct_tree_cover_change_aoi",
      "pct_tree_cover_baseline_pedestrian_area",
      "pct_tree_cover_scenario_pedestrian_area",
      "pct_tree_cover_change_pedestrian_area",
      "n_tree_baseline_pedestrian_area",
      "n_tree_change_pedestrian_area",
      "n_tree_scenario_pedestrian_area",
      "pct_tree_cover_achievable_pedestrian_area",
      "tree_cover_progress_pedestrian_area",
      "mean_air_temp_1500_baseline_aoi",
      # "mean_air_temp_1500_scenario_aoi",
      # "mean_air_temp_1500_change_aoi",
      "mean_air_temp_1500_change_aoi",
      "pct_air_temp_impact_1500_aoi",
      "area_pedestrian"
    ),
    value = c(
      tree_cover_bl_aoi * 100,
      tree_cover_sc_aoi * 100,
      (tree_cover_sc_aoi - tree_cover_bl_aoi) * 100,
      tree_cover_bl_ped * 100,
      tree_cover_sc_ped * 100,
      (tree_cover_sc_ped - tree_cover_bl_ped) * 100,
      tree_n_baseline_pedestrian,
      tree_n_scenario_pedestrian,
      tree_n_scenario_pedestrian + tree_n_baseline_pedestrian,
      tree_cover_achievable_ped,
      (tree_cover_sc_ped - tree_cover_bl_ped) / (target_coverage - tree_cover_bl_ped) * 100,
      baseline_mean_air_temp_1500,
      # scenario_mean_air_temp_1500,
      # change_mean_air_temp_1500,
      -3.3 * (tree_cover_sc_aoi - tree_cover_bl_aoi),
      100,
      pedestrian_area
    )
  )
  
  # Save results
  ensure_s3_prefix("wri-cities-tcm", glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics"))
  
  bind_rows(results, tree_metrics) |>
    mutate(
      application_id       = "ccl",
      cities_id            = city,
      areas_of_interest_id = str_replace(aoi_name, "-", "_"),
      interventions_id     = infra,
      scenarios_id         = glue("{infra}__{scenario}"),
      date                 = date,
      value                = round(value, 2)
    ) |>
    write_s3(glue("wri-cities-tcm/{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics/metrics__{infra}__{scenario}.csv"))
}


# ── cool roofs ────────────────────────────────────────────────────────────────

calc_cool_roofs_metrics <- function(city, aoi_name, tiles_aoi, infra, scenario, bucket_prefix = "city_projects") {
  
  baseline_folder <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline")
  cells <- load_tile_cells(glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline"))
  scenario_folder <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/{infra}/{scenario}")
  
  baseline_met_data <- read_met(baseline_folder, "met_era5_hottest_days.csv")
  scenario_met_data <- read_met(scenario_folder, "reduced_temps.csv")
  
  date <- baseline_met_data |> slice(1) |> mutate(date = glue("{Year}_{Month}_{Day}")) |> pull(date)
  
  baseline_refl <- as_reflectivity(load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/reflectivity__baseline__baseline.tif"), cells))
  scenario_refl <- as_reflectivity(load_scenario_reflectivity(tiles_aoi, scenario_folder, baseline_folder, infra, scenario, cells))
  buildings <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/building-areas__baseline__baseline.tif"), cells) |> subst(0, NA)
  
  aoi <- st_read(glue("{aws_http}/{baseline_folder}/aoi__baseline__baseline.geojson")) |>
    st_transform(st_crs(baseline_refl))
  
  baseline_refl <- baseline_refl |> crop(aoi) |> mask(aoi)
  scenario_refl <- scenario_refl |> crop(aoi) |> mask(aoi)
  buildings       <- buildings       |> crop(aoi) |> mask(aoi)
  
  ach <- achievable_reflectivity_rast(city, baseline_refl, buildings, baseline_folder, tiles_aoi, cells)
  ach_refl      <- ach$rast        |> crop(aoi) |> mask(aoi)
  
  nonbuild_area_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/non-building-areas__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
  
  px_area          <- cellSize(baseline_refl)
  nonbuild_area    <- global(px_area * nonbuild_area_rast, "sum", na.rm = TRUE)[1, 1]
  nonbuild_crop    <- nonbuild_area_rast |> crop(baseline_refl)
  
  # Cool roof vectors
  buildings_vect <- load_cool_roof_buildings(tiles_aoi, scenario_folder, infra, scenario, aoi, cells) |>
    st_drop_geometry()
  
  cool_roofs_baseline <- buildings_vect |> filter(median_alb >= cool_roof_alb)
  cool_roofs_scenario <- buildings_vect |> filter(median_alb >= cool_roof_alb | updated)
  
  baseline_roof_alb <- mean(buildings_vect$median_alb, na.rm = TRUE)
  scenario_roof_alb <- buildings_vect |>
    mutate(updated_alb = case_when(updated ~ cool_roof_alb, !updated ~ median_alb)) |>
    summarize(mean = mean(updated_alb, na.rm = TRUE)) |>
    pull(mean)
  
  baseline_cool_roof_area  <- sum(cool_roofs_baseline$area_m2)
  scenario_cool_roof_area  <- sum(cool_roofs_scenario$area_m2)
  technical_cool_roof_area <- sum(buildings_vect$area_m2)
  
  refl_target_val      <- ach$target
  refl_target_low_val  <- ach$target_low
  refl_target_high_val <- ach$target_high
  
  baseline_reflectivity  <- mean(values(baseline_refl), na.rm = TRUE) 
  scenario_reflectivity  <- mean(values(scenario_refl), na.rm = TRUE) 
  achievable_reflectivity <- mean(values(ach_refl), na.rm = TRUE) 
  
  baseline_mean_air_temp_1200 <- baseline_met_data |> filter(Hour == 12) |> pull(Temperature)
  baseline_mean_air_temp_1500 <- baseline_met_data |> filter(Hour == 15) |> pull(Temperature)
  baseline_mean_air_temp_1800 <- baseline_met_data |> filter(Hour == 18) |> pull(Temperature)
  scenario_mean_air_temp_1200 <- scenario_met_data |> filter(Hour == 12) |> pull(Temperature)
  scenario_mean_air_temp_1500 <- scenario_met_data |> filter(Hour == 15) |> pull(Temperature)
  scenario_mean_air_temp_1800 <- scenario_met_data |> filter(Hour == 18) |> pull(Temperature)
  
  scalar_metrics <- tibble(
    indicators_id = c(
      "cool_roof_reflectivity_achievable",
      "cool_roof_reflectivity_high_achievable",
      "cool_roof_reflectivity_low_achievable",
      "mean_reflectivity_achievable_aoi",
      "pct_air_temp_impact_1500_aoi",
      "area_cool_roof_baseline",
      "mean_air_temp_1200_baseline_aoi",
      "mean_air_temp_1500_baseline_aoi",
      "mean_air_temp_1800_baseline_aoi",
      "mean_reflectivity_baseline_aoi",
      "mean_roof_reflectivity_baseline",
      "area_cool_roof_change",
      "mean_air_temp_1200_change_aoi",
      "mean_air_temp_1500_change_aoi",
      "mean_air_temp_1800_change_aoi",
      "mean_reflectivity_change_aoi",
      "mean_roof_reflectivity_change",
      "cool_roofs_progress_aoi",
      "reflectivity_progress_aoi",
      "area_cool_roof_scenario",
      "mean_air_temp_1200_scenario_aoi",
      "mean_air_temp_1500_scenario_aoi",
      "mean_air_temp_1800_scenario_aoi",
      "mean_reflectivity_scenario_aoi",
      "mean_roof_reflectivity_scenario",
      "area_cool_roof_technical",
      "area_nonbuilding",
      "mean_air_temp_1500_change_impact_area"
    ),
    value = c(
      refl_target_val,
      refl_target_high_val,
      refl_target_low_val,
      achievable_reflectivity,
      100,
      baseline_cool_roof_area,
      baseline_mean_air_temp_1200,
      baseline_mean_air_temp_1500,
      baseline_mean_air_temp_1800,
      baseline_reflectivity,
      baseline_roof_alb * 100,
      scenario_cool_roof_area - baseline_cool_roof_area,
      scenario_mean_air_temp_1200 - baseline_mean_air_temp_1200,
      scenario_mean_air_temp_1500 - baseline_mean_air_temp_1500,
      scenario_mean_air_temp_1800 - baseline_mean_air_temp_1800,
      scenario_reflectivity - baseline_reflectivity,
      (scenario_roof_alb - baseline_roof_alb) * 100,
      (scenario_cool_roof_area - baseline_cool_roof_area) /
        (technical_cool_roof_area - baseline_cool_roof_area) * 100,
      (scenario_reflectivity - baseline_reflectivity) /
        (achievable_reflectivity - baseline_reflectivity) * 100,
      scenario_cool_roof_area,
      scenario_mean_air_temp_1200,
      scenario_mean_air_temp_1500,
      scenario_mean_air_temp_1800,
      scenario_reflectivity,
      scenario_roof_alb * 100,
      technical_cool_roof_area,
      nonbuild_area,
      scenario_mean_air_temp_1500 - baseline_mean_air_temp_1500
    )
  )
  
  utci_metrics <- tibble()
  
  for (time in c("1200", "1500", "1800")) {
    
    baseline_utci_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    scenario_utci_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-{time}__{infra}__{scenario}.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    utci_diff_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-{time}__{infra}__{scenario}__vs-baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    baseline_utci_cat_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-cat-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    scenario_utci_cat_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-cat-{time}__{infra}__{scenario}.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    imp <- impact_stats(utci_diff_rast)
    
    bl_nb <- mean_utci_masked(baseline_utci_rast, nonbuild_crop)
    sc_nb <- mean_utci_masked(scenario_utci_rast, nonbuild_crop)
    
    bl_hr_nb <- calc_binary_hot_area_pct(baseline_utci_cat_rast, area_mask_rast = nonbuild_crop)
    sc_hr_nb <- calc_binary_hot_area_pct(scenario_utci_cat_rast, area_mask_rast = nonbuild_crop)
    
    metrics <- tibble(
      indicators_id = c(
        glue("mean_utci_{time}_baseline_nonbuilding_area"),
        glue("mean_utci_{time}_scenario_nonbuilding_area"),
        glue("mean_utci_{time}_change_nonbuilding_area"),
        glue("pct_high_risk_utci_{time}_baseline_nonbuilding_area"),
        glue("pct_high_risk_utci_{time}_scenario_nonbuilding_area"),
        glue("pct_high_risk_utci_{time}_change_nonbuilding_area"),
        glue("max_utci_{time}_change_impact_area"),
        glue("mean_utci_{time}_change_impact_area"),
        glue("pct_utci_impact_{time}_aoi")
      ),
      value = c(
        bl_nb,
        sc_nb,
        sc_nb - bl_nb,
        bl_hr_nb,
        sc_hr_nb,
        sc_hr_nb - bl_hr_nb,
        imp$max,
        imp$mean,
        imp$pct
      )
    )
    
    utci_metrics <- bind_rows(utci_metrics, metrics)
  }
  
  # Save results
  ensure_s3_prefix("wri-cities-tcm", glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics"))
  
  bind_rows(scalar_metrics, utci_metrics) |>
    mutate(
      date                 = date,
      application_id       = "ccl",
      cities_id            = city,
      areas_of_interest_id = aoi_name,
      interventions_id     = "cool_roofs",
      scenarios_id         = paste("cool_roofs", str_replace(scenario, "-", "_"), sep = "_"),
      value                = round(value, 2)
    ) |>
    write_s3(glue("wri-cities-tcm/{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics/metrics__{infra}__{scenario}.csv"))
}


# ── shade structures ──────────────────────────────────────────────────────────

calc_shade_structures_metrics <- function(city, aoi_name, tiles_aoi, infra, scenario, bucket_prefix = "city_projects") {
  
  library(geoarrow)
  library(sfarrow)
  
  baseline_folder <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline")
  cells <- load_tile_cells(glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline"))
  scenario_folder <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/{infra}/{scenario}")
  
  aoi <- st_read(glue("{aws_http}/{baseline_folder}/aoi__baseline__baseline.geojson"))
  
  # work in the rasters' projected CRS (some AOI files are stored in lon/lat)
  aoi <- st_transform(aoi, st_crs(cells))
  parks <- st_read(glue("{aws_http}/{scenario_folder}/parks__{infra}__{scenario}.geojson")) |>
    clip_to_aoi(aoi)
  park_area <- sum(as.numeric(st_area(parks)))
  shade_structures <- st_read(glue("{aws_http}/{scenario_folder}/structures__{infra}__{scenario}.geojson")) |>
    st_transform(st_crs(aoi)) |>
    st_filter(aoi)
  
  scenario_tiles <- intersect(list_tiles(glue("s3://wri-cities-tcm/{bucket_prefix}/{city}/{aoi_name}/scenarios/{infra}/{scenario}/")), tiles_aoi)
  
  met_data <- read_met(baseline_folder, "met_era5_hottest_days.csv")
  date <- met_data |> slice(1) |> mutate(date = glue("{Year}_{Month}_{Day}")) |> pull(date)

  template_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-1200__baseline__baseline.tif"), cells) |>
    crop(aoi) |> mask(aoi)
  
  results <- tibble()
  
  for (time in c("1200", "1500", "1800")) {
    
    baseline_utci_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    scenario_utci_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{scenario_tiles}/ccl_layers/utci-{time}__{infra}__{scenario}.tif"), cells) |> mosaic(baseline_utci_rast, fun = "first") |>
      crop(aoi) |> mask(aoi)
    
    baseline_shade_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/shade-{time}__baseline__baseline.tif"), cells) > 0
    baseline_shade_rast <- baseline_shade_rast |> 
      crop(aoi) |> mask(aoi)
    
    scenario_shade_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{scenario_tiles}/ccl_layers/shade-{time}__{infra}__{scenario}.tif"), cells) > 0
    scenario_shade_rast <- mosaic(scenario_shade_rast, baseline_shade_rast, fun = "first") |> 
      crop(aoi) |> mask(aoi)
    
    baseline_shade_dist_rast <- shade_distance_rast(time, baseline_folder, cells = cells) |>
      crop(aoi) |> crop(template_rast) |> mask(aoi) |> mask(template_rast)
    
    scenario_shade_dist_rast <- shade_distance_rast(time, baseline_folder, infra, scenario, scenario_folder, cells = cells) |>
      crop(aoi) |> crop(template_rast) |> mask(aoi) |> mask(template_rast)

    # Change = the saved scenario-minus-baseline map, read like the other metrics.
    # (Subtracting the two UTCI maps here instead counts tiny floating-point
    # differences outside the parks as impact.) Tiles with no park scenario run
    # are the baseline itself, so their change is 0.
    utci_diff_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{scenario_tiles}/ccl_layers/utci-{time}__{infra}__{scenario}__vs-baseline.tif"), cells) |>
      mosaic(baseline_utci_rast * 0, fun = "first") |>
      crop(aoi) |> mask(aoi)
    
    baseline_utci_cat_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-cat-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    scenario_utci_cat_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{scenario_tiles}/ccl_layers/utci-cat-{time}__{infra}__{scenario}.tif"), cells) |> mosaic(baseline_utci_cat_rast, fun = "first") |>
      crop(aoi) |> mask(aoi)
    
    imp <- impact_stats(utci_diff_rast)
    
    bl_shade_parks <- mean(values(baseline_shade_rast |> mask(parks)), na.rm = TRUE)
    sc_shade_parks <- mean(values(scenario_shade_rast |> mask(parks)), na.rm = TRUE)
    
    bl_utci_parks  <- mean(values(baseline_utci_rast |> mask(parks)), na.rm = TRUE)
    sc_utci_parks  <- mean(values(scenario_utci_rast |> mask(parks)), na.rm = TRUE)
    
    bl_dist_parks  <- mean(values(baseline_shade_dist_rast |> mask(parks)), na.rm = TRUE)
    sc_dist_parks  <- mean(values(scenario_shade_dist_rast |> mask(parks)), na.rm = TRUE)
    
    ach_dist_parks <- exactextractr::exact_extract(baseline_shade_dist_rast, parks, "mean", force_df = TRUE) |>
      quantile(0.1, na.rm = TRUE)
    
    bl_hr_parks <- calc_binary_hot_area_pct(baseline_utci_cat_rast, area_mask_vect = parks)
    sc_hr_parks <- calc_binary_hot_area_pct(scenario_utci_cat_rast, area_mask_vect = parks)
    
    metrics <- tibble(
      indicators_id = c(
        glue("mean_utci_{time}_baseline_parks"),
        glue("mean_utci_{time}_scenario_parks"),
        glue("mean_utci_{time}_change_parks"),
        glue("pct_shade_cover_{time}_baseline_parks"),
        glue("pct_shade_cover_{time}_scenario_parks"),
        glue("pct_shade_cover_{time}_change_parks"),
        glue("mean_distance_shade_cover_{time}_baseline_parks"),
        glue("mean_distance_shade_cover_{time}_scenario_parks"),
        glue("mean_distance_shade_cover_{time}_change_parks"),
        glue("mean_distance_shade_cover_{time}_achievable_parks"),
        glue("mean_distance_shade_cover_{time}_progress_parks"),
        glue("pct_high_risk_utci_{time}_baseline_parks"),
        glue("pct_high_risk_utci_{time}_scenario_parks"),
        glue("pct_high_risk_utci_{time}_change_parks"),
        glue("max_utci_{time}_change_impact_area"),
        glue("mean_utci_{time}_change_impact_area"),
        glue("pct_utci_impact_{time}_aoi")
      ),
      value = c(
        bl_utci_parks,
        sc_utci_parks,
        sc_utci_parks - bl_utci_parks,
        bl_shade_parks * 100,
        sc_shade_parks * 100,
        (sc_shade_parks - bl_shade_parks) * 100,
        bl_dist_parks,
        sc_dist_parks,
        sc_dist_parks - bl_dist_parks,
        ach_dist_parks,
        (sc_dist_parks - bl_dist_parks) / (ach_dist_parks - bl_dist_parks) * 100,
        bl_hr_parks,
        sc_hr_parks,
        sc_hr_parks - bl_hr_parks,
        imp$max,
        imp$mean,
        imp$pct
      )
    )
    
    results <- bind_rows(results, metrics)
  }
  
  # Save results
  ensure_s3_prefix("wri-cities-tcm", glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics"))
  
  bind_rows(
    results,
    tibble(
      indicators_id = c("n_shade_structures_change_parks", "area_parks"),
      value         = c(nrow(shade_structures), park_area)
    )
  ) |>
    mutate(
      date                 = date,
      application_id       = "ccl",
      cities_id            = city,
      areas_of_interest_id = aoi_name,
      interventions_id     = infra,
      scenarios_id         = scenario,
      value                = round(value, 2)
    ) |>
    write_s3(glue("wri-cities-tcm/{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics/metrics__{infra}__{scenario}.csv"))
}


# ── cool roofs + trees (combo) ────────────────────────────────────────────────

calc_cool_roofs_trees_metrics <- function(city, aoi_name, tiles_aoi, infra, scenario, bucket_prefix = "city_projects") {
  
  baseline_folder     <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline")
  cells <- load_tile_cells(glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline"))
  scenario_folder     <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/{infra}/{scenario}")
  open_urban_aws_http <- glue("{aws_http}/OpenUrban/{city}")
  
  baseline_met_data <- read_met(baseline_folder, "met_era5_hottest_days.csv")
  scenario_met_data <- read_met(scenario_folder, "reduced_temps.csv")
  
  date <- baseline_met_data |> slice(1) |> mutate(date = glue("{Year}_{Month}_{Day}")) |> pull(date)
  
  aoi <- st_read(glue("{aws_http}/{baseline_folder}/aoi__baseline__baseline.geojson"))
  
  ped_area_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/pedestrian-areas__baseline__baseline.tif"), cells)
  aoi <- aoi |> st_transform(st_crs(ped_area_rast))
  ped_area_rast <- ped_area_rast |> crop(aoi) |> mask(aoi)
  
  px_area         <- cellSize(ped_area_rast)
  pedestrian_area <- global(px_area * ped_area_rast, "sum", na.rm = TRUE)[1, 1]
  
  nonbuild_area_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/non-building-areas__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
  nonbuild_area <- global(px_area * nonbuild_area_rast, "sum", na.rm = TRUE)[1, 1]
  
  template_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-1200__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
  ped_crop      <- ped_area_rast     |> crop(template_rast)
  nonbuild_crop <- nonbuild_area_rast |> crop(template_rast)
  
  results <- tibble()
  
  for (time in c("1200", "1500", "1800")) {
    
    baseline_shade_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/shade-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi) > 0
    
    scenario_shade_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/shade-{time}__{infra}__{scenario}.tif"), cells) |> crop(aoi) |> mask(aoi) > 0
    
    baseline_utci_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    scenario_utci_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-{time}__{infra}__{scenario}.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    baseline_shade_dist_rast <- shade_distance_rast(time, baseline_folder, cells = cells) |>
      crop(aoi) |> crop(template_rast) |> mask(aoi) |> mask(template_rast)
    
    scenario_shade_dist_rast <- shade_distance_rast(time, baseline_folder, infra, scenario, scenario_folder, cells = cells) |>
      crop(aoi) |> crop(template_rast) |> mask(aoi) |> mask(template_rast)
    
    utci_diff_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-{time}__{infra}__{scenario}__vs-baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    baseline_utci_cat_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/utci-cat-{time}__baseline__baseline.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    scenario_utci_cat_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/utci-cat-{time}__{infra}__{scenario}.tif"), cells) |> crop(aoi) |> mask(aoi)
    
    imp <- impact_stats(utci_diff_rast)
    
    bl_aoi <- mean_utci_masked(baseline_utci_rast)
    sc_aoi <- mean_utci_masked(scenario_utci_rast)
    bl_ped <- mean_utci_masked(baseline_utci_rast, ped_crop)
    sc_ped <- mean_utci_masked(scenario_utci_rast, ped_crop)
    bl_nb  <- mean_utci_masked(baseline_utci_rast, nonbuild_crop)
    sc_nb  <- mean_utci_masked(scenario_utci_rast, nonbuild_crop)
    
    bl_hr_nb <- calc_binary_hot_area_pct(baseline_utci_cat_rast, area_mask_rast = nonbuild_crop)
    sc_hr_nb <- calc_binary_hot_area_pct(scenario_utci_cat_rast, area_mask_rast = nonbuild_crop)
    
    metrics <- tibble(
      indicators_id = c(
        glue("mean_utci_{time}_baseline_aoi"),
        glue("mean_utci_{time}_scenario_aoi"),
        glue("mean_utci_{time}_change_aoi"),
        glue("pct_shade_cover_{time}_baseline_aoi"),
        glue("pct_shade_cover_{time}_scenario_aoi"),
        glue("pct_shade_cover_{time}_change_aoi"),
        glue("mean_distance_shade_cover_{time}_baseline_aoi"),
        glue("mean_distance_shade_cover_{time}_scenario_aoi"),
        glue("mean_distance_shade_cover_{time}_change_aoi"),
        
        glue("mean_utci_{time}_baseline_pedestrian_area"),
        glue("mean_utci_{time}_scenario_pedestrian_area"),
        glue("mean_utci_{time}_change_pedestrian_area"),
        glue("pct_shade_cover_{time}_baseline_pedestrian_area"),
        glue("pct_shade_cover_{time}_scenario_pedestrian_area"),
        glue("pct_shade_cover_{time}_change_pedestrian_area"),
        glue("mean_distance_shade_cover_{time}_baseline_pedestrian_area"),
        glue("mean_distance_shade_cover_{time}_scenario_pedestrian_area"),
        glue("mean_distance_shade_cover_{time}_change_pedestrian_area"),
        
        glue("mean_utci_{time}_baseline_nonbuilding_area"),
        glue("mean_utci_{time}_scenario_nonbuilding_area"),
        glue("mean_utci_{time}_change_nonbuilding_area"),
        glue("pct_shade_cover_{time}_baseline_nonbuilding_area"),
        glue("pct_shade_cover_{time}_scenario_nonbuilding_area"),
        glue("pct_shade_cover_{time}_change_nonbuilding_area"),
        glue("mean_distance_shade_cover_{time}_baseline_nonbuilding_area"),
        glue("mean_distance_shade_cover_{time}_scenario_nonbuilding_area"),
        glue("mean_distance_shade_cover_{time}_change_nonbuilding_area"),
        glue("pct_high_risk_utci_{time}_baseline_nonbuilding_area"),
        glue("pct_high_risk_utci_{time}_scenario_nonbuilding_area"),
        glue("pct_high_risk_utci_{time}_change_nonbuilding_area"),
        
        glue("max_utci_{time}_change_impact_area"),
        glue("mean_utci_{time}_change_impact_area"),
        glue("pct_utci_impact_{time}_aoi")
      ),
      value = c(
        bl_aoi,
        sc_aoi,
        sc_aoi - bl_aoi,
        shade_pct_masked(baseline_shade_rast),
        shade_pct_masked(scenario_shade_rast),
        shade_pct_masked(scenario_shade_rast) - shade_pct_masked(baseline_shade_rast),
        shade_dist_masked(baseline_shade_dist_rast),
        shade_dist_masked(scenario_shade_dist_rast),
        shade_dist_masked(scenario_shade_dist_rast) - shade_dist_masked(baseline_shade_dist_rast),
        
        bl_ped,
        sc_ped,
        sc_ped - bl_ped,
        shade_pct_masked(baseline_shade_rast, ped_crop),
        shade_pct_masked(scenario_shade_rast, ped_crop),
        shade_pct_masked(scenario_shade_rast, ped_crop) - shade_pct_masked(baseline_shade_rast, ped_crop),
        shade_dist_masked(baseline_shade_dist_rast, ped_crop),
        shade_dist_masked(scenario_shade_dist_rast, ped_crop),
        shade_dist_masked(scenario_shade_dist_rast, ped_crop) - shade_dist_masked(baseline_shade_dist_rast, ped_crop),
        
        bl_nb,
        sc_nb,
        sc_nb - bl_nb,
        shade_pct_masked(baseline_shade_rast, nonbuild_crop),
        shade_pct_masked(scenario_shade_rast, nonbuild_crop),
        shade_pct_masked(scenario_shade_rast, nonbuild_crop) - shade_pct_masked(baseline_shade_rast, nonbuild_crop),
        shade_dist_masked(baseline_shade_dist_rast, nonbuild_crop),
        shade_dist_masked(scenario_shade_dist_rast, nonbuild_crop),
        shade_dist_masked(scenario_shade_dist_rast, nonbuild_crop) - shade_dist_masked(baseline_shade_dist_rast, nonbuild_crop),
        bl_hr_nb,
        sc_hr_nb,
        sc_hr_nb - bl_hr_nb,
        
        imp$max,
        imp$mean,
        imp$pct
      )
    )
    
    results <- bind_rows(results, metrics)
  }
  
  # Trees
  baseline_tree_rast <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/tree-cover__baseline__baseline.tif"), cells) |> subst(from = NA, 0) |> crop(template_rast) |> mask(aoi)
  
  scenario_tree_rast <- load_tiles(glue("{aws_http}/{scenario_folder}/{tiles_aoi}/ccl_layers/tree-cover__{infra}__{scenario}.tif"), cells) |> subst(from = NA, 0) |> crop(template_rast) |> mask(aoi)
  
  tree_cover_bl_aoi  <- mean(values(baseline_tree_rast, na.rm = TRUE))
  tree_cover_sc_aoi  <- mean(values(scenario_tree_rast, na.rm = TRUE))
  tree_cover_bl_ped  <- mean(values(mask(baseline_tree_rast, ped_crop, maskvalues = c(0, NA)), na.rm = TRUE))
  tree_cover_sc_ped  <- mean(values(mask(scenario_tree_rast, ped_crop, maskvalues = c(0, NA)), na.rm = TRUE))
  
  baseline_tree_points <- load_baseline_tree_points(tiles_aoi, baseline_folder, aoi, cells)
  pedestrian_vals <- terra::extract(ped_crop, vect(baseline_tree_points))
  baseline_tree_points$pedestrian <- pedestrian_vals[[2]]
  tree_n_baseline_pedestrian <- nrow(baseline_tree_points |> filter(pedestrian == 1))
  
  tree_n_scenario_pedestrian <- count_new_trees(city, aoi_name, scenario_folder, infra, scenario, aoi)
  
  target_coverage           <- load_tree_achievable(city, open_urban_aws_http)
  tree_cover_achievable_ped <- target_coverage * 100
  
  # Cool roof layers
  baseline_refl <- as_reflectivity(load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/reflectivity__baseline__baseline.tif"), cells))
  scenario_refl <- as_reflectivity(load_scenario_reflectivity(tiles_aoi, scenario_folder, baseline_folder, infra, scenario, cells))
  buildings <- load_tiles(glue("{aws_http}/{baseline_folder}/{tiles_aoi}/ccl_layers/building-areas__baseline__baseline.tif"), cells) |> subst(0, NA)
  
  baseline_refl <- baseline_refl |> crop(aoi) |> mask(aoi)
  scenario_refl <- scenario_refl |> crop(aoi) |> mask(aoi)
  buildings       <- buildings       |> crop(aoi) |> mask(aoi)
  
  ach <- achievable_reflectivity_rast(city, baseline_refl, buildings, baseline_folder, tiles_aoi, cells)
  ach_refl      <- ach$rast        |> crop(aoi) |> mask(aoi)
  
  buildings_vect <- load_cool_roof_buildings(tiles_aoi, scenario_folder, infra, scenario, aoi, cells) |>
    st_drop_geometry()
  
  cool_roofs_baseline  <- buildings_vect |> filter(median_alb >= cool_roof_alb)
  cool_roofs_scenario  <- buildings_vect |> filter(median_alb >= cool_roof_alb | updated)
  baseline_roof_alb    <- mean(buildings_vect$median_alb, na.rm = TRUE)
  scenario_roof_alb    <- buildings_vect |>
    mutate(updated_alb = case_when(updated ~ cool_roof_alb, !updated ~ median_alb)) |>
    summarize(mean = mean(updated_alb, na.rm = TRUE)) |> pull(mean)
  
  baseline_cool_roof_area  <- sum(cool_roofs_baseline$area_m2)
  scenario_cool_roof_area  <- sum(cool_roofs_scenario$area_m2)
  technical_cool_roof_area <- sum(buildings_vect$area_m2)
  
  refl_target_val      <- ach$target
  refl_target_low_val  <- ach$target_low
  refl_target_high_val <- ach$target_high
  
  baseline_reflectivity   <- mean(values(baseline_refl), na.rm = TRUE)
  scenario_reflectivity   <- mean(values(scenario_refl), na.rm = TRUE)
  achievable_reflectivity <- mean(values(ach_refl),      na.rm = TRUE)
  
  baseline_mean_air_temp_1200 <- baseline_met_data |> filter(Hour == 12) |> pull(Temperature)
  baseline_mean_air_temp_1500 <- baseline_met_data |> filter(Hour == 15) |> pull(Temperature)
  baseline_mean_air_temp_1800 <- baseline_met_data |> filter(Hour == 18) |> pull(Temperature)
  scenario_mean_air_temp_1200 <- scenario_met_data |> filter(Hour == 12) |> pull(Temperature)
  scenario_mean_air_temp_1500 <- scenario_met_data |> filter(Hour == 15) |> pull(Temperature)
  scenario_mean_air_temp_1800 <- scenario_met_data |> filter(Hour == 18) |> pull(Temperature)
  
  tree_cover_change_aoi <- tree_cover_sc_aoi - tree_cover_bl_aoi 
  
  scalar_metrics <- tibble(
    indicators_id = c(
      "pct_tree_cover_baseline_aoi",
      "pct_tree_cover_scenario_aoi",
      "pct_tree_cover_change_aoi",
      "pct_tree_cover_baseline_pedestrian_area",
      "pct_tree_cover_scenario_pedestrian_area",
      "pct_tree_cover_change_pedestrian_area",
      "n_tree_baseline_pedestrian_area",
      "n_tree_change_pedestrian_area",
      "n_tree_scenario_pedestrian_area",
      "pct_tree_cover_achievable_pedestrian_area",
      "tree_cover_progress_pedestrian_area",
      "area_pedestrian",
      "area_cool_roof_baseline",
      "area_cool_roof_scenario",
      "area_cool_roof_technical",
      "area_cool_roof_change",
      "cool_roof_reflectivity_achievable",
      "cool_roof_reflectivity_low_achievable",
      "cool_roof_reflectivity_high_achievable",
      "mean_reflectivity_baseline_aoi",
      "mean_reflectivity_scenario_aoi",
      "mean_reflectivity_achievable_aoi",
      "mean_reflectivity_change_aoi",
      "mean_roof_reflectivity_baseline",
      "mean_roof_reflectivity_scenario",
      "mean_roof_reflectivity_change",
      "reflectivity_progress_aoi",
      "cool_roofs_progress_aoi",
      "mean_air_temp_1200_baseline_aoi",
      "mean_air_temp_1500_baseline_aoi",
      "mean_air_temp_1800_baseline_aoi",
      "mean_air_temp_1200_scenario_aoi",
      "mean_air_temp_1500_scenario_aoi",
      "mean_air_temp_1800_scenario_aoi",
      "mean_air_temp_1200_change_aoi",
      "mean_air_temp_1500_change_aoi",
      "mean_air_temp_1800_change_aoi",
      "mean_air_temp_1500_change_impact_area",
      "pct_air_temp_impact_1500_aoi",
      "area_nonbuilding"
    ),
    value = c(
      tree_cover_bl_aoi * 100,
      tree_cover_sc_aoi * 100,
      tree_cover_change_aoi * 100,
      tree_cover_bl_ped * 100,
      tree_cover_sc_ped * 100,
      (tree_cover_sc_ped - tree_cover_bl_ped) * 100,
      tree_n_baseline_pedestrian,
      tree_n_scenario_pedestrian,
      tree_n_scenario_pedestrian + tree_n_baseline_pedestrian,
      tree_cover_achievable_ped,
      (tree_cover_sc_ped - tree_cover_bl_ped) / (target_coverage - tree_cover_bl_ped) * 100,
      pedestrian_area,
      baseline_cool_roof_area,
      scenario_cool_roof_area,
      technical_cool_roof_area,
      scenario_cool_roof_area - baseline_cool_roof_area,
      refl_target_val,
      refl_target_low_val,
      refl_target_high_val,
      baseline_reflectivity,
      scenario_reflectivity,
      achievable_reflectivity,
      scenario_reflectivity - baseline_reflectivity,
      baseline_roof_alb * 100,
      scenario_roof_alb * 100,
      (scenario_roof_alb - baseline_roof_alb) * 100,
      (scenario_reflectivity - baseline_reflectivity) /
        (achievable_reflectivity - baseline_reflectivity) * 100,
      (scenario_cool_roof_area - baseline_cool_roof_area) /
        (technical_cool_roof_area - baseline_cool_roof_area) * 100,
      baseline_mean_air_temp_1200,
      baseline_mean_air_temp_1500,
      baseline_mean_air_temp_1800,
      scenario_mean_air_temp_1200,
      scenario_mean_air_temp_1500,
      scenario_mean_air_temp_1800,
      scenario_mean_air_temp_1200 - baseline_mean_air_temp_1200,
      scenario_mean_air_temp_1500 - baseline_mean_air_temp_1500,
      scenario_mean_air_temp_1800 - baseline_mean_air_temp_1800,
      tree_cover_change_aoi * (-3.3) + (scenario_mean_air_temp_1500 - baseline_mean_air_temp_1500),
      100,
      nonbuild_area
    )
  )
  
  # Save results
  ensure_s3_prefix("wri-cities-tcm", glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics"))
  
  bind_rows(results, scalar_metrics) |>
    mutate(
      date                 = date,
      application_id       = "ccl",
      cities_id            = city,
      areas_of_interest_id = aoi_name,
      interventions_id     = infra,
      scenarios_id         = glue("{infra}__{scenario}"),
      value                = round(value, 2)
    ) |>
    write_s3(glue("wri-cities-tcm/{bucket_prefix}/{city}/{aoi_name}/scenarios/metrics/metrics__{infra}__{scenario}.csv"))
}
