# Recover a GeoParquet file's true CRS straight from its embedded "geo" file
# metadata (via arrow, reading only the footer/schema - no row data), rather
# than relying on sfarrow's CRS parsing. sfarrow (as of 0.4.1) fails to parse
# the CRS of GeoParquet files written with schema v1.0.0's PROJJSON format
# (e.g. by geopandas) - st_read_parquet() silently returns st_crs() == NA for
# those files even though they carry a valid, correctly-specified CRS.
read_parquet_crs <- function(url) {
  pf <- arrow::ParquetFileReader$create(url)
  geo_raw <- pf$GetSchema()$metadata[["geo"]]
  if (is.null(geo_raw)) return(sf::st_crs(NA))

  geo <- jsonlite::fromJSON(geo_raw, simplifyVector = FALSE)
  primary_col <- geo$primary_column %||% "geometry"
  crs_field <- geo$columns[[primary_col]]$crs

  # Per the GeoParquet spec, an absent/null crs field defaults to OGC:CRS84
  # (WGS84 lon/lat).
  if (is.null(crs_field)) return(sf::st_crs(4326))
  if (is.character(crs_field)) return(sf::st_crs(crs_field))

  # PROJJSON, parsed into a nested list by fromJSON(). st_crs() needs a plain
  # character string here - jsonlite::toJSON()'s "json"-classed return value
  # is silently rejected (treated as NA) rather than erroring.
  sf::st_crs(as.character(jsonlite::toJSON(crs_field, auto_unbox = TRUE)))
}

# Read a GeoParquet vector, recovering its true CRS from file metadata (see
# read_parquet_crs()) when sfarrow fails to parse it, then reproject.
read_openurban_vec <- function(url, crs) {
  vec <- sfarrow::st_read_parquet(url)
  if (is.na(sf::st_crs(vec))) {
    true_crs <- read_parquet_crs(url)
    if (is.na(true_crs)) {
      stop("No CRS in the file and none recoverable from its metadata: ", url)
    }
    sf::st_crs(vec) <- true_crs
  }
  sf::st_transform(vec, crs)
}

rast_retry <- function(path, attempts = 6, base_sleep = 0.5, quiet = FALSE) {
  last_err <- NULL
  
  for (i in seq_len(attempts)) {
    r <- tryCatch(
      terra::rast(path),
      error = function(e) { last_err <<- e; NULL }
    )
    
    if (!is.null(r)) return(r)
    
    # exponential-ish backoff with jitter
    sleep <- base_sleep * (1.6 ^ (i - 1)) + stats::runif(1, 0, 0.25)
    if (!quiet) message(sprintf("rast() failed (%d/%d). Retrying in %.2fs: %s", i, attempts, sleep, path))
    Sys.sleep(sleep)
  }
  
  stop(sprintf("[rast_retry] Failed after %d attempts:\n%s\n%s",
               attempts, path, conditionMessage(last_err)), call. = FALSE)
}

# Write to s3 
write_s3 <- function(obj, file_path) {
  s3_uri <- glue("s3://{file_path}")
  
  # parse bucket/key
  p   <- sub("^s3://", "", s3_uri)
  bkt <- sub("/.*", "", p)
  key <- sub("^[^/]+/", "", p)
  ext <- tolower(tools::file_ext(key))
  tmp <- tempfile(fileext = paste0(".", ext))
  
  # write to a local temp file
  # write to a local temp file (supports Parquet for spatial and tabular data)
  if (inherits(obj, "sf") || inherits(obj, "sfc")) {
    
    # support Parquet for sf/sfc
    if (ext %in% c("parquet", "pq")) {
      if (inherits(obj, "sfc")) obj <- sf::st_as_sf(obj)
      if (!requireNamespace("sfarrow", quietly = TRUE)) {
        stop("Package 'sfarrow' is required to write Parquet with sf geometry.")
      }
      sfarrow::st_write_parquet(obj, tmp)
      ctype <- "application/octet-stream"  # keep 2nd fn style (not fancy MIME)
      
    } else {
      # Original 2nd-function sf/sfc behavior
      if (inherits(obj, "sfc")) obj <- sf::st_as_sf(obj)
      sf::st_write(obj, tmp, delete_dsn = TRUE, quiet = TRUE)
      ctype <- if (ext %in% c("geojson", "json")) "application/geo+json" else "application/octet-stream"
    }
    
  } else if (inherits(obj, "SpatRaster")) {
    writeRaster(obj, tmp, overwrite = TRUE)
    ctype <- if (ext %in% c("tif","tiff")) "image/tiff" else "application/octet-stream"
    
  } else if (inherits(obj, c("RasterLayer", "RasterStack", "RasterBrick"))) {
    # for objects from the {raster} package
    raster::writeRaster(obj, tmp, overwrite = TRUE)
    ctype <- if (ext %in% c("tif","tiff")) "image/tiff" else "application/octet-stream"
    
  } else if (ext == "csv") {                  
    write_csv(obj, file = tmp)
    ctype <- "application/octet-stream"
    
  } else if (ext == "txt") {
    # Save exactly like write_delim() output, then upload tmp to S3
    # Choose your delimiter; \t is typical for .txt tab-delimited tables
    readr::write_delim(obj, file = tmp, delim = "\t")
    ctype <- "text/plain"
    
  } else {
    stop("Unsupported extension: ", ext)
  }
  
  # upload
  raw <- readBin(tmp, "raw", file.info(tmp)$size)
  s3$put_object(Bucket = bkt, Key = key, Body = raw, ContentType = ctype)
  unlink(tmp)
  invisible(s3_uri)
}

# Make sure an S3 prefix exists
ensure_s3_prefix <- function(bucket, prefix){
  s3 <- paws::s3()
  # normalize: single trailing slash, no leading slash
  prefix <- str_replace_all(prefix, "/+", "/")
  prefix <- str_remove(prefix, "^/")
  if (!str_ends(prefix, "/")) prefix <- paste0(prefix, "/")
  # create zero-byte object to materialize the "folder"
  s3$put_object(
    Bucket = bucket,
    Key    = prefix,
    Body   = raw(0)  # zero bytes
  )
  invisible(prefix)
}

# Copy files in S3
s3_copy_vec <- function(from, to,
                            from_bucket,
                            to_bucket,
                            overwrite = TRUE,
                            quiet = FALSE,
                            dryrun = FALSE) {
  stopifnot(length(from) == length(to))
  
  norm_key <- function(k) sub("^/+", "", k)  # remove leading /
  mk_s3 <- function(bucket, key) {
    sprintf("s3://%s/%s", sub("^s3://", "", sub("/+$", "", bucket)), norm_key(key))
  }
  
  results <- vector("list", length(from))
  
  for (i in seq_along(from)) {
    src <- mk_s3(from_bucket, from[i])
    dst <- mk_s3(to_bucket,   to[i])
    
    # aws s3 cp behavior:
    # - By default it WILL overwrite.
    # - To avoid overwriting, we do a HEAD check first via `aws s3api head-object`.
    if (!overwrite) {
      head_cmd <- c("aws", "s3api", "head-object",
                    "--bucket", sub("^s3://", "", sub("/+$", "", to_bucket)),
                    "--key", norm_key(to[i]))
      head_out <- suppressWarnings(system2(head_cmd[1], head_cmd[-1],
                                           stdout = TRUE, stderr = TRUE))
      head_status <- attr(head_out, "status")
      if (is.null(head_status)) head_status <- 0L
      if (!quiet) message("HEAD ", dst)
      if (head_status == 0L) {
        if (!quiet) message("SKIP (exists): ", dst)
        results[[i]] <- list(ok = TRUE, skipped = TRUE, src = src, dst = dst, msg = "exists")
        next
      }
    }
    
    cmd <- c("aws", "s3", "cp", src, dst)
    if (dryrun) cmd <- c(cmd, "--dryrun")
    if (quiet)  cmd <- c(cmd, "--only-show-errors")
    
    if (!quiet) message("CP ", src, " -> ", dst)
    
    out <- suppressWarnings(system2(cmd[1], cmd[-1], stdout = TRUE, stderr = TRUE))
    status <- attr(out, "status"); if (is.null(status)) status <- 0
    
    results[[i]] <- list(
      ok = (status == 0),
      skipped = FALSE,
      src = src,
      dst = dst,
      status = status,
      output = paste(out, collapse = "\n")
    )
    
    if (!quiet && status != 0) {
      message("ERROR (status ", status, "):\n", results[[i]]$output)
    }
  }
  
  # Return a simple logical vector invisibly + attach details
  ok <- vapply(results, function(x) isTRUE(x$ok), logical(1))
  attr(ok, "details") <- results
  ok
}



# Function to load and merge rasters from a list of paths
merge_retry <- function(rasters, attempts = 6, base_sleep = 0.5, quiet = FALSE) {
  last_err <- NULL
  
  for (i in seq_len(attempts)) {
    out <- tryCatch(
      do.call(terra::merge, rasters),
      error = function(e) { last_err <<- e; NULL }
    )
    
    if (!is.null(out)) return(out)
    
    sleep <- base_sleep * (1.6 ^ (i - 1)) + stats::runif(1, 0, 0.25)
    if (!quiet) message(sprintf("merge() failed (%d/%d). Retrying in %.2fs", i, attempts, sleep))
    Sys.sleep(sleep)
  }
  
  stop(sprintf("[merge_retry] Failed after %d attempts:\n%s",
               attempts, conditionMessage(last_err)), call. = FALSE)
}

load_and_merge <- function(paths, quiet = FALSE) {
  stopifnot(length(paths) > 0)
  
  rasters <- lapply(paths, function(p) rast_retry(p, quiet = quiet))
  
  if (length(rasters) == 1) return(rasters[[1]])
  
  merge_retry(rasters, quiet = quiet)
}

# Get tile ids
# prefix helper: ensure it ends with a single slash
norm_prefix <- function(x) sub("/+$", "/", paste0(sub("^/+", "", x), "/"))

# list_tiles <- function(bucket, prefix) {
#   prefix <- norm_prefix(prefix)
#   tiles <- character()
#   token <- NULL
#   
#   repeat {
#     resp <- s3$list_objects_v2(
#       Bucket = bucket,
#       Prefix = prefix,
#       Delimiter = "/",                  # <- needed to get folder-like prefixes
#       ContinuationToken = token
#     )
#     
#     # 1) Folders directly under prefix (CommonPrefixes)
#     if (!is.null(resp$CommonPrefixes)) {
#       from_prefixes <- vapply(resp$CommonPrefixes, `[[`, character(1), "Prefix") |>
#         basename() |>                     # e.g., "tile_00383/"
#         str_remove("/$") |>
#         str_extract("tile_\\d{5}")
#       tiles <- c(tiles, from_prefixes)
#     }
#     
#     # 2) Also parse any object keys returned on this page (in case tiles are deeper)
#     if (!is.null(resp$Contents)) {
#       from_keys <- vapply(resp$Contents, `[[`, character(1), "Key") |>
#         str_extract("tile_\\d{5}")
#       tiles <- c(tiles, from_keys)
#     }
#     
#     if (isTRUE(resp$IsTruncated)) {
#       token <- resp$NextContinuationToken
#     } else break
#   }
#   
#   tiles <- tiles[!is.na(tiles)] |> unique() |> sort()
#   tiles
# }

list_tiles <- function(folder_s3_url, profile = "cities-data-dev") {
  # Normalize: ensure trailing slash so `aws s3 ls` treats it as a "folder"
  folder_s3_url <- sub("/?$", "/", folder_s3_url)

  # profile = NA means "use whatever default/instance-role credentials are
  # already active" (e.g. on an EC2 instance with no named profile) -- omit
  # --profile entirely rather than passing an empty/invalid value.
  args <- if (is.na(profile)) {
    c("s3", "ls", folder_s3_url)
  } else {
    c("s3", "ls", folder_s3_url, "--profile", profile)
  }

  lines <- system2(
    "aws",
    args,
    stdout = TRUE,
    stderr = TRUE
  )
  
  tile_lines <- grep("^[[:space:]]*PRE[[:space:]]+tile_[0-9]+/", lines, value = TRUE)
  sub("^[[:space:]]*PRE[[:space:]]+(tile_[0-9]+)/$", "\\1", tile_lines)
}

# Find the yyyy_dd stamp used in Shadow_yyyy_dd_1200D.tif
find_shadow_stamp <- function(bucket, baseline_folder, tile_id, profile = "cities-data-dev") {
  # Folder containing the Shadow rasters for a tile
  s3_dir <- sprintf("s3://%s/%s/%s/tcm_results/met_era5_hottest_days/", bucket, baseline_folder, tile_id)
  
  # List files in the folder (profile = NA omits --profile; see list_tiles())
  args <- if (is.na(profile)) {
    c("s3", "ls", s3_dir)
  } else {
    c("s3", "ls", s3_dir, "--profile", profile)
  }
  lines <- system2(
    "aws",
    args,
    stdout = TRUE,
    stderr = TRUE
  )
  
  # Find a matching filename
  m <- regmatches(
    lines,
    regexec("Shadow_(\\d{4}_\\d{1,3})_1200D\\.tif", lines)
  )
  
  stamps <- vapply(m, function(x) if (length(x) >= 2) x[2] else NA_character_, character(1))
  stamps <- unique(stats::na.omit(stamps))
  
  if (length(stamps) == 0) {
    stop("No Shadow_*_1200D.tif files found in: ", s3_dir)
  }
  if (length(stamps) > 1) {
    stop("Multiple yyyy_dd stamps found in ", s3_dir, ": ", paste(stamps, collapse = ", "))
  }
  
  stamps[[1]]
}

list_s3_keys <- function(bucket, prefix) {
  keys <- character(0)
  token <- NULL
  
  repeat {
    resp <- s3$list_objects_v2(
      Bucket = bucket,
      Prefix = prefix,
      ContinuationToken = token
    )
    
    if (!is.null(resp$Contents) && length(resp$Contents) > 0) {
      keys <- c(keys, vapply(resp$Contents, function(x) x$Key, character(1)))
    }
    
    if (isTRUE(resp$IsTruncated)) {
      token <- resp$NextContinuationToken
    } else {
      break
    }
  }
  
  keys
}

download_s3_files <- function(bucket,
                              s3_keys,
                              local_dir,
                              quiet = TRUE,
                              overwrite = TRUE) {
  # bucket: "wri-cities-tcm"
  # s3_keys: character vector of S3 keys (relative to bucket)
  # local_dir: local directory to download into
  # Result:
  #   local_dir/<filename>
  
  stopifnot(length(s3_keys) > 0)
  
  dir.create(local_dir, recursive = TRUE, showWarnings = FALSE)
  
  for (key in s3_keys) {
    key <- sub("^s3://", "", key)
    key <- sub(paste0("^", bucket, "/"), "", key)
    
    filename <- basename(key)
    local_path <- file.path(local_dir, filename)
    
    args <- c(
      "s3", "cp",
      sprintf("s3://%s/%s", bucket, key),
      local_path
    )
    
    if (!overwrite) args <- c(args, "--no-clobber")
    if (quiet)     args <- c(args, "--only-show-errors")
    
    res <- system2("aws", args, stdout = TRUE, stderr = TRUE)
    status <- attr(res, "status")
    
    if (!is.null(status) && status != 0) {
      stop("AWS download failed for ", key, ":\n", paste(res, collapse = "\n"))
    }
  }
  
  invisible(local_dir)
}

s3_exists <- function(bucket, key) {
  system2(
    "aws",
    c("s3api", "head-object",
      "--bucket", bucket,
      "--key", key),
    stdout = FALSE,
    stderr = FALSE
  ) == 0
}


# ---- New tree points: run stamp and fresh-run clean-up ----------------------

# Each run of a tree scenario gets one run id. Every new tree point written gets
# the run id and date, so points from different runs can be told apart later.
start_tree_run <- function() {
  options(tree_run_id = format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"))
  invisible(getOption("tree_run_id"))
}

stamp_tree_points <- function(pts) {
  if (is.null(getOption("tree_run_id"))) start_tree_run()
  id <- getOption("tree_run_id")
  pts$run_id   <- id
  pts$run_date <- as.character(as.Date(substr(id, 1, 8), format = "%Y%m%d"))
  pts
}

# A fresh run starts from empty per-tile point files: delete any left by an
# earlier run in this scenario folder. A resume does not call this and keeps
# appending to the files already there.
clear_tile_tree_points <- function(bucket, scenario_folder, scenario) {
  keys <- list_s3_keys(bucket, glue("{scenario_folder}/"))
  old <- grep(glue("/ccl_layers/new-tree-points__trees__{scenario}\\.geojson$"), keys, value = TRUE)
  for (k in old) s3$delete_object(Bucket = bucket, Key = k)
  message("Removed ", length(old), " per-tile new tree point files from an earlier run")
  invisible(length(old))
}
