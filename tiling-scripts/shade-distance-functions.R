# Distance to shade, calculated once across all tiles of an area.
#
# Distance to the nearest shaded pixel must not be calculated tile by tile,
# because the nearest shade for a pixel near a tile edge can be in the next tile.
# The shade maps are modelled output, so border pixels are not used where another
# tile square already covers the ground. Each tile's shade map is trimmed to its
# own square on every side that borders another tile of the area; on a side with
# no neighbouring tile (the outer edge of the area) the border pixels are kept,
# so shade just outside the area can still count. The trimmed maps are mosaicked,
# distance is calculated on the mosaic, and the result is cut back to each tile's
# square before it is saved.

source(here::here("tiling-scripts", "utils.R"))

# Extent to keep for tile `t`: its own square, widened to the shade map's own
# extent on sides that have no neighbouring tile in `squares`.
shade_keep_extent <- function(t, squares, map_ext, tol = 1) {
  me <- squares[[t]]
  others <- squares[names(squares) != t]
  overlaps_y <- function(o) o["ymin"] < me["ymax"] - tol && o["ymax"] > me["ymin"] + tol
  overlaps_x <- function(o) o["xmin"] < me["xmax"] - tol && o["xmax"] > me["xmin"] + tol
  has_west  <- any(vapply(others, function(o) abs(o["xmax"] - me["xmin"]) < tol && overlaps_y(o), logical(1)))
  has_east  <- any(vapply(others, function(o) abs(o["xmin"] - me["xmax"]) < tol && overlaps_y(o), logical(1)))
  has_south <- any(vapply(others, function(o) abs(o["ymax"] - me["ymin"]) < tol && overlaps_x(o), logical(1)))
  has_north <- any(vapply(others, function(o) abs(o["ymin"] - me["ymax"]) < tol && overlaps_x(o), logical(1)))
  terra::ext(
    if (has_west)  me["xmin"] else min(me["xmin"], map_ext[1]),
    if (has_east)  me["xmax"] else max(me["xmax"], map_ext[2]),
    if (has_south) me["ymin"] else min(me["ymin"], map_ext[3]),
    if (has_north) me["ymax"] else max(me["ymax"], map_ext[4])
  )
}

# shade_rasts: named list (tile name -> SpatRaster, shade > 0 means shade)
# squares: named list (tile name -> c(xmin, xmax, ymin, ymax) in the rasters' CRS).
# It may list more tiles than shade_rasts (tiles without a shade map): those are
# neighbours for the trimming rule only.
# Returns a named list of distance rasters, one per tile in shade_rasts, cut to
# the tile square.
shade_distance_stitched <- function(shade_rasts, squares) {
  trimmed <- lapply(names(shade_rasts), function(t) {
    r <- shade_rasts[[t]]
    sq <- lapply(squares, function(s) stats::setNames(s, c("xmin", "xmax", "ymin", "ymax")))
    terra::crop(r, shade_keep_extent(t, sq, as.vector(terra::ext(r))))
  })
  mosaic <- if (length(trimmed) == 1) trimmed[[1]] else terra::mosaic(terra::sprc(trimmed), fun = "first")
  dist <- terra::distance(terra::subst(mosaic > 0, 0, NA))
  out <- lapply(names(shade_rasts), function(t) terra::crop(dist, terra::ext(squares[[t]])))
  stats::setNames(out, names(shade_rasts))
}

# Same result as shade_distance_stitched(), but calculated block by block so memory
# use does not grow with the size of the area. Tiles are grouped into blocks of
# `block_size` x `block_size` tile squares; each block is calculated together with a
# ring of `ring` tile widths of neighbouring tiles around it, and the result is cut
# back to the block's own tiles. A cell's distance is exact when its nearest shade
# is inside the block or the ring; otherwise it is the distance to the nearest shade
# within the ring (or NA when there is none there).
#
# read_shade: function(tile name) -> SpatRaster or NULL (read only when needed)
# squares: named list of ALL tile squares of the area (also those without shade
#   maps), so the shared-side trimming rule sees every neighbour.
# tiles: tiles that get a distance raster.
# on_block: optional function(named list of distance rasters), called after each
#   block; when given, results are handed over block by block and not kept, so
#   very large areas fit in memory (the function then returns the tile names done).
# Returns a named list of distance rasters (one per tile in `tiles` that has a
# shade map), cut to the tile square.
shade_distance_blocks <- function(read_shade, squares, tiles, block_size = 4, ring = 1, tol = 1, on_block = NULL) {
  sq <- lapply(squares, function(s) stats::setNames(s, c("xmin", "xmax", "ymin", "ymax")))
  tile_w <- stats::median(vapply(sq, function(s) s[["xmax"]] - s[["xmin"]], numeric(1)))
  x0 <- min(vapply(sq, function(s) s[["xmin"]], numeric(1)))
  y0 <- min(vapply(sq, function(s) s[["ymin"]], numeric(1)))
  col <- vapply(sq[tiles], function(s) floor((s[["xmin"]] - x0 + tol) / tile_w), numeric(1))
  row <- vapply(sq[tiles], function(s) floor((s[["ymin"]] - y0 + tol) / tile_w), numeric(1))
  block_id <- paste(floor(col / block_size), floor(row / block_size))
  out <- list()
  for (b in unique(block_id)) {
    block_tiles <- tiles[block_id == b]
    bx <- range(unlist(lapply(sq[block_tiles], function(s) c(s[["xmin"]], s[["xmax"]]))))
    by <- range(unlist(lapply(sq[block_tiles], function(s) c(s[["ymin"]], s[["ymax"]]))))
    reach <- ring * tile_w + tol
    context <- names(sq)[vapply(sq, function(s) {
      s[["xmax"]] > bx[1] - reach && s[["xmin"]] < bx[2] + reach &&
        s[["ymax"]] > by[1] - reach && s[["ymin"]] < by[2] + reach
    }, logical(1))]
    # reading is lazy, so a dropped connection can surface while calculating:
    # read and calculate together, and try the block again a few times
    d <- NULL
    for (attempt in 1:4) {
      d <- tryCatch({
        rasts <- list()
        for (t in context) { r <- read_shade(t); if (!is.null(r)) rasts[[t]] <- r }
        block_tiles <- intersect(block_tiles, names(rasts))
        if (length(block_tiles) == 0) list() else shade_distance_stitched(rasts, squares)
      }, error = function(e) { message("  [shade distance] block failed (", attempt, "/4): ", conditionMessage(e)); Sys.sleep(5 * attempt); NULL })
      if (!is.null(d)) break
    }
    if (is.null(d)) stop("shade distance block failed after 4 attempts: ", paste(block_tiles, collapse = ", "))
    if (length(d) == 0) next
    if (is.null(on_block)) out[block_tiles] <- d[block_tiles]
    else { on_block(d[block_tiles]); out[block_tiles] <- NA }
  }
  if (is.null(on_block)) out[intersect(tiles, names(out))] else names(out)
}

# The unbuffered tile grid (tile squares) saved with the area's baseline.
read_unbuffered_tile_grid <- function(aws_http, baseline_folder) {
  sf::st_read(glue("{aws_http}/{baseline_folder}/metadata/.qgis_data/unbuffered_tile_grid.geojson"), quiet = TRUE)
}

# Distance layers for one time of day, calculated block by block.
# `tiles` are the tiles that get distance layers. `context_tiles` also feed the
# calculation: where the scenario has no shade map for a context tile (for example a
# shade structure scenario, modelled only on park tiles), the baseline shade map
# stands in, because the scenario leaves shade there unchanged. Tile squares come
# from `cells`, the unbuffered tile grid (an sf object with a tile_name column).
# Returns a named list of distance rasters, cut to the tile squares.
calc_shade_distance_layers <- function(aws_http, folder, infra, scenario, h, tiles, cells,
                                       baseline_folder = NULL, context_tiles = tiles,
                                       block_size = 4, ring = 1, on_block = NULL, scenario_tiles = tiles) {
  context_tiles <- union(tiles, context_tiles)
  read_shade <- function(t) {
    # tiles without a scenario shade map use the baseline map (the scenario leaves shade there unchanged)
    use_baseline <- !is.null(baseline_folder) && !(t %in% scenario_tiles)
    path <- if (use_baseline) glue("{baseline_folder}/{t}/ccl_layers/shade-{h}__baseline__baseline.tif")
            else glue("{folder}/{t}/ccl_layers/shade-{h}__{infra}__{scenario}.tif")
    r <- tryCatch(rast_retry(glue("{aws_http}/{path}")), error = function(e) NULL)
    if (is.null(r)) message("  [shade distance] no shade map for ", t, " at ", h, "; not used")
    r
  }
  crs_txt <- NULL
  for (t in tiles) { r <- read_shade(t); if (!is.null(r)) { crs_txt <- terra::crs(r); break } }
  if (is.null(crs_txt)) return(list())
  squares <- lapply(context_tiles, function(t) {
    as.vector(terra::ext(terra::vect(sf::st_transform(cells[cells$tile_name == t, ], crs_txt))))
  })
  names(squares) <- context_tiles
  shade_distance_blocks(read_shade, squares, tiles, block_size = block_size, ring = ring, on_block = on_block)
}

# Saves shade-distance-{time}__{infra}__{scenario}.tif per tile for `folder`. When
# `baseline_folder` is given (scenarios), the change from baseline is saved too.
# The calculation is described in calc_shade_distance_layers(). Results are written
# block by block. `before_write` (optional) is called before each block is written,
# for example to refresh credentials; `done_log` (optional) is a file that collects
# the names of finished tiles ("time tile" per line), and tiles already listed in it
# are skipped, so an interrupted run can be repeated.
write_shade_distance <- function(bucket, aws_http, folder, infra, scenario, tiles, cells,
                                 baseline_folder = NULL,
                                 context_tiles = tiles,
                                 times = c("1200", "1500", "1800"),
                                 before_write = NULL, done_log = NULL) {
  done <- if (!is.null(done_log) && file.exists(done_log)) readLines(done_log) else character()
  for (h in times) {
    todo <- tiles[!(paste(h, tiles) %in% done)]
    if (length(todo) == 0) next
    n_written <- 0
    on_block <- function(dists) {
      if (!is.null(before_write)) before_write()
      for (t in names(dists)) {
        write_s3(dists[[t]], glue("{bucket}/{folder}/{t}/ccl_layers/shade-distance-{h}__{infra}__{scenario}.tif"))
        if (!is.null(baseline_folder)) {
          base_d <- rast_retry(glue("{aws_http}/{baseline_folder}/{t}/ccl_layers/shade-distance-{h}__baseline__baseline.tif"))
          diff_d <- dists[[t]] - terra::crop(base_d, dists[[t]])
          write_s3(diff_d, glue("{bucket}/{folder}/{t}/ccl_layers/shade-distance-{h}__{infra}__{scenario}__vs-baseline.tif"))
        }
      }
      n_written <<- n_written + length(dists)
      if (!is.null(done_log)) cat(paste(h, names(dists)), file = done_log, sep = "\n", append = TRUE)
    }
    calc_shade_distance_layers(aws_http, folder, infra, scenario, h, todo, cells,
                               baseline_folder, union(tiles, context_tiles), on_block = on_block,
                               scenario_tiles = tiles)
    message("  [shade distance] ", h, ": ", n_written, " tiles written")
  }
  invisible(TRUE)
}
