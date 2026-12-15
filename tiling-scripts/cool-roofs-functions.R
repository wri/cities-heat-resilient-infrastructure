library(geoarrow)
library(sfarrow)
library(exactextractr)


source(here("tiling-scripts", "utils.R"))

# bucket_prefix is the top-level folder in the bucket (e.g. "city_projects" or
# "city_projects_CORRECT"). All reads and writes use it, so a run on a copy never
# touches the original folder.
calc_air_temp_delta <- function(city, scenario, aoi, aoi_name, bucket_prefix = "city_projects"){
  
  # list tiles
  scenario_path <- glue("{bucket_prefix}/{city}/{aoi_name}/scenarios/cool-roofs/{scenario}")
  tiles <- list_tiles(glue("s3://wri-cities-tcm/{scenario_path}"))
  
  # load and merge scenario
  scenario_alb_diff <- load_and_merge(glue("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/{scenario_path}/{tiles}/ccl_layers/reflectivity__cool-roofs__{scenario}__vs-baseline.tif"))
  
  # The saved change map is reflectivity (0-100). The air temperature rule below
  # is written for albedo (0-1), so convert before using it.
  refl_delta <- global(mask(scenario_alb_diff, aoi), fun = "mean", na.rm = TRUE)$mean
  alb_delta <- refl_delta / 100
  
  ###### CALCULATE TEMP CHAGE ######
  # from Krayenhoff et al. 2021 DOI 10.1088/1748-9326/abdcf1
  
  # 0.1 increase in albedo results in a 0.6 C reduction in air temp for midday clear-sky conditiosn
  
  ###### ADJUST TO 12:00, 15:00, 18:00 TEMP CHANGE ######
  
  dT_12 <- round(alb_delta * 6, 2)
  dT_15 <- round(0.935315 * dT_12, 2)
  dT_18 <- round(0.646853 * dT_12, 2)
  
  air_temp_reductions <- tribble(
    ~ Hour, ~ reduction,
    12, dT_12,
    15, dT_15,
    18, dT_18
  )
  
  write_s3(air_temp_reductions, 
           glue("wri-cities-tcm/{bucket_prefix}/{city}/{aoi_name}/scenarios/cool-roofs/{scenario}/metadata/met_files/air_temp_reductions.csv"))
  
  # Modify the met file with the updated air temperatures
  met_path <- glue("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/{bucket_prefix}/{city}/{aoi_name}/scenarios/baseline/baseline/metadata/met_files/met_era5_hottest_days.csv")
  lines <- readLines(met_path, warn = FALSE)
  
  line1 <- lines[1]  # keep as-is
  line2 <- lines[2]  # keep as-is
  line3 <- lines[3]  # keep as-is (true header)
  
  # --- parse only the tabular portion (header + data) ---
  # Use the exact header line3, plus the data rows
  tab_lines <- lines[3:length(lines)]
  
  dat <- read_csv(I(tab_lines), show_col_types = FALSE) %>% 
    left_join(air_temp_reductions, by = "Hour") %>%
    mutate(Temperature = Temperature - reduction) %>%
    select(-reduction)
  
  tmp_rows <- tempfile(fileext = ".csv")
  write_csv(dat, tmp_rows, col_names = FALSE)
  
  tmp_out <- tempfile(fileext = ".csv")
  new_lines <- c(line1, line2, line3, readLines(tmp_rows, warn = FALSE))
  writeLines(new_lines, tmp_out, useBytes = TRUE)
  
  out_s3 <- glue("s3://wri-cities-tcm/{bucket_prefix}/{city}/{aoi_name}/scenarios/cool-roofs/{scenario}/metadata/met_files/reduced_temps.csv")
  
  # ---- upload to S3 ----
  res <- system2(
    "aws",
    c("s3", "cp", tmp_out, out_s3, "--only-show-errors"),
    stdout = TRUE, stderr = TRUE
  )
  status <- attr(res, "status")
  if (!is.null(status) && status != 0) {
    stop("aws s3 cp failed:\n", paste(res, collapse = "\n"))
  }
  
  
}

# The model reads albedo on a 0-1 scale from raster_files; ccl_layers holds the
# same map as reflectivity (0-100). Write the 0-1 copy the model is run with.
write_model_albedo <- function(reflectivity, bucket, scenario_folder, t, scenario) {
  ensure_s3_prefix(bucket, glue("{scenario_folder}/{t}/raster_files"))
  write_s3(reflectivity / 100, glue("{bucket}/{scenario_folder}/{t}/raster_files/albedo__cool-roofs__{scenario}.tif"))
}

update_albedo <- function(city = city,
                          aoi = aoi,
                          aoi_name = aoi_name,
                          bucket = bucket,
                          aws_http = aws_http,
                          city_folder = city_folder,
                          baseline_folder = baseline_folder,
                          infra = "cool-roofs",
                          tiles_aoi = tiles_aoi,
                          buffered_tile_grid = buffered_tile_grid,
                          area_threshold = 2000){
  
  country <- strsplit(city, "-")[[1]][1]
  
  # Get buildings
  open_urban_aws_http <- glue("{aws_http}/OpenUrban/{city}")
  buildings_path <- glue("{open_urban_aws_http}/buildings/buildings_all.parquet")
  buildings <- st_read_parquet(buildings_path, quiet = TRUE) %>% 
    st_transform(st_crs(aoi)) %>% 
    # Filter to only buildings that intersect the aoi
    st_filter(aoi) %>% 
    select(id) %>% 
    mutate(area_m2 = as.numeric(units::set_units(st_area(.), m^2))) 
  
  # One virtual mosaic of all the area's albedo files, built before the tile loop.
  # Each roof's median is taken from this mosaic, so a roof that crosses a tile
  # edge gets one value from the whole roof, not a part-roof value per tile.
  # Border pixels are fine here because albedo is input data, not model output.
  albedo_urls <- glue("{aws_http}/{baseline_folder}/{tiles_aoi}/raster_files/cif_albedo_cloud_masked.tif")
  albedo_ok <- vapply(albedo_urls, function(u) {
    !is.null(tryCatch(rast_retry(u), error = function(e) NULL))
  }, logical(1))
  if (!any(albedo_ok)) stop("No albedo files found for ", city, "/", aoi_name)
  albedo_mosaic <- terra::vrt(paste0("/vsicurl/", albedo_urls[albedo_ok]))
  
  for (t in tiles_aoi){
    
    tile <- buffered_tile_grid %>% 
      filter(tile_name == t)
    
    # Filter to buildings in tile
    tile_buildings <- buildings %>% 
      st_filter(tile)
    
    # Load data
    albedo <- tryCatch(
      rast_retry(glue("{aws_http}/{baseline_folder}/{t}/raster_files/cif_albedo_cloud_masked.tif")),
      error = function(e) NULL
    )
    
    reflectivity <- albedo * 100
    
    if (is.null(albedo)) {
      print(glue("{t} is missing albedo data"))
      next
    }
    
    if (nrow(tile_buildings) == 0) {

      for (s in c("all-buildings", "large-buildings")){
        # Ensure prefix
        scenario_folder <- glue("{city_folder}/scenarios/{infra}/{s}")
        ensure_s3_prefix(bucket, glue("{scenario_folder}/{t}/ccl_layers"))

        # Write raster
        write_s3(reflectivity, glue("{bucket}/{scenario_folder}/{t}/ccl_layers/reflectivity__cool-roofs__{s}.tif"))
        write_model_albedo(reflectivity, bucket, scenario_folder, t, s)

        diff_reflectivity <- reflectivity
        values(diff_reflectivity) <- 0
        write_s3(diff_reflectivity, glue("{bucket}/{scenario_folder}/{t}/ccl_layers/reflectivity__cool-roofs__{s}__vs-baseline.tif"))
      }


      print(glue("{t} has no buildings"))
      next
    }
    
    # median of the whole roof, from the mosaic of all tiles (not just this tile's map)
    med_build_alb <- exactextractr::exact_extract(albedo_mosaic, tile_buildings, 'median', force_df = TRUE)
    tile_buildings <- tile_buildings %>% 
      add_column(median_alb = med_build_alb$median)
    
    # if city is in the U.S. use the slope classification
    if (country == "USA"){
      
      open_urban <- rast_retry(glue("{aws_http}/{baseline_folder}/{t}/raster_files/cif_open_urban.tif"))
      build_slope <- exactextractr::exact_extract(open_urban, tile_buildings, 'mode', force_df = TRUE) 
      
      tile_buildings <- tile_buildings %>% 
        add_column(lulc = build_slope$mode) %>% 
        mutate(slope = case_when(lulc %in% c(600, 601, 611, 620, 621) ~ "low",
                                 lulc %in% c(602, 610, 612, 622) ~ "high",
                                 .default = NA),
               cool_roof_alb = if_else(slope == "low", 0.62, 0.28))
    } else {
      # Buildings are considered high-slope if they are less than 821 m2 in size
      tile_buildings <- tile_buildings %>% 
        mutate(slope = if_else(area_m2 > 821, "low", "high"),
               cool_roof_alb   = if_else(slope == "low", 0.62, 0.28))
    }
    
    for (s in c("all-buildings", "large-buildings")){
      scenario <- s
      
      # Ensure prefix
      scenario_folder <- glue("{city_folder}/scenarios/{infra}/{scenario}")
      ensure_s3_prefix(bucket, glue("{scenario_folder}/{t}/ccl_layers"))
      
      # Filter based on building size
      if (scenario == "all-buildings"){
        tile_buildings <- tile_buildings %>% 
          mutate(updated = case_when(median_alb < cool_roof_alb ~ TRUE,
                                     .default = FALSE))
  
        tile_buildings_s <- tile_buildings %>% 
          filter(updated == TRUE)

      } else if (scenario == "large-buildings"){
        tile_buildings <- tile_buildings %>% 
          mutate(updated = case_when(area_m2 >= area_threshold & median_alb < cool_roof_alb ~ TRUE,
                                     .default = FALSE))
        
        tile_buildings_s <- tile_buildings %>% 
          filter(updated == TRUE)
      }
      
      # Filter to only buildings with medians below cool roof albedos
      
      
      write_s3(tile_buildings, glue("{bucket}/{scenario_folder}/{t}/ccl_layers/buildings__cool-roofs__{scenario}.geojson"))
      
      if (nrow(tile_buildings_s) == 0) {
        # Write raster
        write_s3(reflectivity, glue("{bucket}/{scenario_folder}/{t}/ccl_layers/reflectivity__cool-roofs__{scenario}.tif"))
        write_model_albedo(reflectivity, bucket, scenario_folder, t, scenario)

        diff_reflectivity <- reflectivity
        values(diff_reflectivity) <- 0
        write_s3(diff_reflectivity, glue("{bucket}/{scenario_folder}/{t}/ccl_layers/reflectivity__cool-roofs__{scenario}__vs-baseline.tif"))

        print(glue("{t} albedo rasters saved for {scenario}"))
        next
      }

      # Rasterize buildings
      build_rast <- rasterize(tile_buildings_s, albedo, field = "cool_roof_alb",
                              background = NA)

      # Mask albedo
      updated_albedo <- terra::ifel(
        is.na(build_rast),
        albedo,
        build_rast
      )
      
      updated_reflectivity <- updated_albedo * 100

      # Albedo difference
      diff_reflectivity <- updated_reflectivity - reflectivity

      # Write raster
      write_s3(updated_reflectivity, glue("{bucket}/{scenario_folder}/{t}/ccl_layers/reflectivity__cool-roofs__{scenario}.tif"))
      write_model_albedo(updated_reflectivity, bucket, scenario_folder, t, scenario)
      write_s3(diff_reflectivity, glue("{bucket}/{scenario_folder}/{t}/ccl_layers/reflectivity__cool-roofs__{scenario}__vs-baseline.tif"))

      print(glue("{t} albedo rasters saved for {scenario}"))

      calc_air_temp_delta(city, scenario, aoi, aoi_name,
                          bucket_prefix = sub("/.*", "", city_folder))
    }
    
  }
  
  
}


