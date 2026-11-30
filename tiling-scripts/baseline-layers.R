# Create baseline data layers: 
##############################

# aoi__baseline__baseline.geojson
# albedo__baseline__baseline.tif
# building-areas__baseline__baseline.tif
# non-building-areas__baseline__baseline.tif
# shade-1500__baseline__baseline.tif
# tree-cover__baseline__baseline.tif
# tree-points__baseline__baseline.tif
# pedestrian-areas__baseline__baseline.tif
# parks__baseline__baseline.tif
# parks-polygons__baseline__baseline.geojson
# building-polygons__baseline__baseline.geosjon



library(terra)
library(sf)
library(glue)
library(sfarrow)
library(arrow)
library(jsonlite)

source(here("tiling-scripts", "utils.R"))
source(here("tiling-scripts", "trees-functions.R"))
source(here("utils", "utci.R"))

save_baseline_layers <- function(city = city,
                                 aoi_name = aoi_name,
                                 bucket = bucket,
                                 aws_http = aws_http,
                                 baseline_folder = baseline_folder,
                                 aoi_path = aoi_path,
                                 tiles_s3 = tiles_s3,
                                 utm = utm){
  
  # AOI
  aoi <- st_read(aoi_path) %>%
    st_transform(utm)
  write_s3(aoi, glue("{bucket}/{baseline_folder}/aoi__baseline__baseline.geojson"))

  # OpenUrban vector inputs (parks + building polygons). These source
  # parquet files are city-wide, not AOI-scoped, so filter to only the
  # features that intersect this AOI before writing them into the baseline
  # folder. These may not exist for every city - don't let a missing source
  # abort the run - record what's missing and warn at the end.
  openurban_vectors_missing <- character(0)
  open_urban_aws_http <- glue("{aws_http}/OpenUrban/{city}")

  filter_and_write_vec <- function(from_url, to) {
    ok <- tryCatch({
      # read_openurban_vec() (tiling-scripts/utils.R) recovers the file's
      # true CRS from its own metadata when sfarrow fails to parse it
      # (happens for GeoParquet files written by geopandas), rather than
      # assuming one - buildings/roads are EPSG:4326 for some cities and
      # already in the local UTM zone for others.
      vec <- read_openurban_vec(from_url, utm) %>%
        st_filter(aoi)
      write_s3(vec, glue("{bucket}/{to}"))
      TRUE
    }, error = function(e) {
      message("Failed to read/filter/write ", from_url, ": ", conditionMessage(e))
      FALSE
    })
    if (!isTRUE(ok)) {
      openurban_vectors_missing <<- c(openurban_vectors_missing, from_url)
    }
    invisible(ok)
  }

  # Parks
  from_park <- glue("{open_urban_aws_http}/open_space/open_space_all.parquet")
  to_park <- glue("{baseline_folder}/parks-polygons__baseline__baseline.parquet")
  filter_and_write_vec(from_park, to_park)

  # Building polygons
  from_build <- glue("{open_urban_aws_http}/buildings/buildings_all.parquet")
  to_build <- glue("{baseline_folder}/building-polygons__baseline__baseline.parquet")
  filter_and_write_vec(from_build, to_build)
  
  # Get date stamp
  stamp <- find_shadow_stamp(bucket, baseline_folder, tiles_s3[[1]])
  
  # per tile
  for (t in tiles_s3){
    print(t)
    
    # Albedo
    alb <- rast(glue("{aws_http}/{baseline_folder}/{t}/raster_files/cif_albedo_cloud_masked.tif")) * 100
    write_s3(alb, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/albedo__baseline__baseline.tif"))

    # Building areas
    lulc <- rast(glue("{aws_http}/{baseline_folder}/{t}/raster_files/cif_open_urban.tif"))

    build_areas <- terra::ifel(lulc >= 600 & lulc < 700, 1, 0)
    write_s3(build_areas, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/building-areas__baseline__baseline.tif"))

    non_build_areas <- abs(build_areas - 1)
    write_s3(non_build_areas, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/non-building-areas__baseline__baseline.tif"))

    # Pedestrian areas
    roads_distance <- distance(subst(lulc == 500, 0, NA))
    ped_area <- (roads_distance > 0) & (roads_distance <= 5) & (lulc != 500) & (lulc != 400)
    write_s3(ped_area, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/pedestrian-areas__baseline__baseline.tif"))

    # Parks
    parks <- lulc == 200
    write_s3(parks, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/parks__baseline__baseline.tif"))
    
    # Shade 
    shade_1200 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/Shadow_{stamp}_1200D.tif"))
    shade_1200 <- ifel(
      is.na(shade_1200), NA,
      ifel(shade_1200 == 0, 1,
           ifel(shade_1200 == 1, 0, 2))
    )
    write_s3(shade_1200, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/shade-1200__baseline__baseline.tif"))
    
    shade_1200 <- shade_1200 > 0
    shade_1200_dist <- distance(shade_1200 %>% subst(0, NA))
    write_s3(shade_1200_dist, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/shade-distance-1200__baseline__baseline.tif"))
    
    shade_1500 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/Shadow_{stamp}_1500D.tif"))
    shade_1500 <- ifel(
      is.na(shade_1500), NA,
      ifel(shade_1500 == 0, 1,
           ifel(shade_1500 == 1, 0, 2))
    )
    write_s3(shade_1500, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/shade-1500__baseline__baseline.tif"))
    
    shade_1500 <- shade_1500 > 0
    shade_1500_dist <- distance(shade_1500 %>% subst(0, NA))
    write_s3(shade_1500_dist, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/shade-distance-1500__baseline__baseline.tif"))
    
    shade_1800 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/Shadow_{stamp}_1800D.tif"))
    shade_1800 <- ifel(
      is.na(shade_1800), NA,
      ifel(shade_1800 == 0, 1,
           ifel(shade_1800 == 1, 0, 2))
    )
    
    write_s3(shade_1800, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/shade-1800__baseline__baseline.tif"))
    
    shade_1800 <- shade_1800 > 0
    shade_1800_dist <- distance(shade_1800 %>% subst(0, NA))
    write_s3(shade_1800_dist, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/shade-distance-1800__baseline__baseline.tif"))

    # times
    times <- c("1200", "1500", "1800")
    
    # build S3 keys (what s3_exists expects)
    utci_keys <- glue(
      "{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCI_{stamp}_{times}D.tif"
    )
    cat_keys <- glue(
      "{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCIcat_{stamp}_{times}D.tif"
    )
    
    # check existence
    utci_exists <- vapply(utci_keys, function(k) s3_exists(bucket, k), logical(1))
    cat_exists  <- vapply(cat_keys,  function(k) s3_exists(bucket, k), logical(1))
    
    # build time if either UTCI or UTCIcat is missing
    need_time <- !(utci_exists & cat_exists)
    
    if (any(need_time)) {
      
      met <- readr::read_csv(
        glue("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/city_projects/{city}/{aoi_name}/scenarios/baseline/baseline/metadata/met_files/met_era5_hottest_days.csv"),
        skip = 2
      )
      
      for (i in which(need_time)) {
        time <- times[i]
        
        if (!utci_exists[i]) {
          
          mrt <- terra::rast(
            glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/Tmrt_{stamp}_{time}D.tif")
          )
          
          utci <- create_utci(mrt, time, met)
          write_s3(utci, glue("wri-cities-tcm/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCI_{stamp}_{time}D.tif"))
        }
        
        if (!cat_exists[i]) {
          utci <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCI_{stamp}_{time}D.tif"))
          utci_class <- utci_risk_cat(utci)
          
          out_cat <- glue("wri-cities-tcm/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCIcat_{stamp}_{time}D.tif")
          write_s3(utci_class, out_cat)
        }
      }
    }
    
    # UTCI
    utci_1200 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCI_{stamp}_1200D.tif")) 
    write_s3(utci_1200, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/utci-1200__baseline__baseline.tif"))

    utci_1500 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCI_{stamp}_1500D.tif")) 
    write_s3(utci_1500, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/utci-1500__baseline__baseline.tif"))

    utci_1800 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCI_{stamp}_1800D.tif")) 
    write_s3(utci_1800, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/utci-1800__baseline__baseline.tif"))

    # UTCI cat
    cat_1200 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCIcat_{stamp}_1200D.tif")) 
    write_s3(cat_1200, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/utci-cat-1200__baseline__baseline.tif"))

    cat_1500 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCIcat_{stamp}_1500D.tif")) 
    write_s3(cat_1500, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/utci-cat-1500__baseline__baseline.tif"))

    cat_1800 <- rast(glue("{aws_http}/{baseline_folder}/{t}/tcm_results/met_era5_hottest_days/UTCIcat_{stamp}_1800D.tif")) 
    write_s3(cat_1800, glue("{bucket}/{baseline_folder}/{t}/ccl_layers/utci-cat-1800__baseline__baseline.tif"))
      

    # Trees
    tree_canopy <- rast(glue("{aws_http}/{baseline_folder}/{t}/raster_files/cif_tree_canopy.tif"))
    city_folder <- glue("city_projects/{city}/{aoi_name}")
    process_trees(tree_canopy, city_folder, baseline_folder, t_id = t)
  }

  # Return the OpenUrban vector sources that could not be copied so the caller
  # can surface a single warning at the very end of the run.
  invisible(openurban_vectors_missing)
}
