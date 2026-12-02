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

# The unbuffered tile grid (tile squares) saved with the area's baseline.
read_unbuffered_tile_grid <- function(aws_http, baseline_folder) {
  sf::st_read(glue("{aws_http}/{baseline_folder}/metadata/.qgis_data/unbuffered_tile_grid.geojson"), quiet = TRUE)
}

# Reads each tile's saved shade map for `folder`, calculates distance across the
# tiles and saves shade-distance-{time}__{infra}__{scenario}.tif per tile. When
# `baseline_folder` is given (scenarios), the change from baseline is saved too.
# `cells` is the unbuffered tile grid (an sf object with a tile_name column).
#
# `tiles` are the tiles that get distance layers. `context_tiles` (default: the
# same) also feed the calculation: where the scenario has no shade map for a
# context tile (for example a shade structure scenario, modelled only on park
# tiles), the baseline shade map stands in, because the scenario leaves shade
# there unchanged.
write_shade_distance <- function(bucket, aws_http, folder, infra, scenario, tiles, cells,
                                 baseline_folder = NULL,
                                 context_tiles = tiles,
                                 times = c("1200", "1500", "1800")) {
  context_tiles <- union(tiles, context_tiles)
  for (h in times) {
    rasts <- list()
    for (t in context_tiles) {
      r <- tryCatch(rast_retry(glue("{aws_http}/{folder}/{t}/ccl_layers/shade-{h}__{infra}__{scenario}.tif")),
                    error = function(e) NULL)
      if (is.null(r) && !is.null(baseline_folder) && !(t %in% tiles)) {
        r <- tryCatch(rast_retry(glue("{aws_http}/{baseline_folder}/{t}/ccl_layers/shade-{h}__baseline__baseline.tif")),
                      error = function(e) NULL)
      }
      if (is.null(r)) { message("  [shade distance] no shade map for ", t, " at ", h, "; not used"); next }
      rasts[[t]] <- r
    }
    if (length(rasts) == 0) next

    crs_txt <- terra::crs(rasts[[1]])
    squares <- lapply(names(rasts), function(t) {
      as.vector(terra::ext(terra::vect(sf::st_transform(cells[cells$tile_name == t, ], crs_txt))))
    })
    names(squares) <- names(rasts)
    # squares of tiles without a shade map still count as neighbours
    missing <- setdiff(cells$tile_name[cells$tile_name %in% context_tiles], names(rasts))
    all_squares <- squares
    for (m in missing) all_squares[[m]] <- as.vector(terra::ext(terra::vect(sf::st_transform(cells[cells$tile_name == m, ], crs_txt))))

    dists <- shade_distance_stitched(rasts, all_squares)

    for (t in intersect(names(dists), tiles)) {
      write_s3(dists[[t]], glue("{bucket}/{folder}/{t}/ccl_layers/shade-distance-{h}__{infra}__{scenario}.tif"))
      if (!is.null(baseline_folder)) {
        base_d <- rast_retry(glue("{aws_http}/{baseline_folder}/{t}/ccl_layers/shade-distance-{h}__baseline__baseline.tif"))
        diff_d <- dists[[t]] - terra::crop(base_d, dists[[t]])
        write_s3(diff_d, glue("{bucket}/{folder}/{t}/ccl_layers/shade-distance-{h}__{infra}__{scenario}__vs-baseline.tif"))
      }
    }
    message("  [shade distance] ", h, ": ", length(dists), " tiles written")
  }
  invisible(TRUE)
}

