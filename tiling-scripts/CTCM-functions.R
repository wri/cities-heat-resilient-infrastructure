# Download CTCM data for scenarios
library(here)
library(tidyverse)
library(terra)
library(sf)
library(yaml)
source(here("tiling-scripts", "utils.R"))

download_tree_data <- function(city, infra, scenario, baseline_folder, scenario_folder, tiles){
  
  # Create folder
  ctcm_setup_path <- file.path("~", "CTCM_data_setup")
  template <- file.path(ctcm_setup_path, "ZZZ_template_city")
  
  # Create setup folder for new run
  run_setup_folder <- file.path(ctcm_setup_path, glue("{city}_{infra}_{scenario}"))
  
  # If setup folder exists, delete it to rewrite
  unlink(run_setup_folder,
         recursive = TRUE,
         force = TRUE)
  
  R.utils::copyDirectory(template, run_setup_folder, overwrite = TRUE)
  
  unlink(file.path(run_setup_folder, "primary_data", "raster_files", "tile_00001"),
         recursive = TRUE,
         force = TRUE)
  
  for (t in tiles){
    
    # copy baseline files
    baseline_tile <- glue("{baseline_folder}/{t}")
    scenario_tile <- glue("{scenario_folder}/{t}")
    base_files <- c(
      # Baseline layers
      glue("{baseline_tile}/raster_files/cif_albedo_cloud_masked.tif"),
      glue("{baseline_tile}/raster_files/cif_dem.tif"),
      glue("{baseline_tile}/raster_files/cif_dsm_ground_build.tif"),
      glue("{baseline_tile}/raster_files/cif_lulc.tif"),
      glue("{baseline_tile}/raster_files/cif_open_urban.tif"),
      
      # scenario layers
      glue("{scenario_tile}/raster_files/tree_canopy.tif")
    )
    
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = base_files,
      local_dir = glue("{run_setup_folder}/primary_data/raster_files/{t}")
    )
    
    intermediate_files <- c(
      # intermediate layers
      glue("{baseline_tile}/processed_data/ctcm_wallaspect.tif"),
      glue("{baseline_tile}/processed_data/ctcm_wallheight.tif")
    )
    
    dir.create(glue("{run_setup_folder}/processed_data/{t}"), recursive = TRUE)
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = intermediate_files,
      local_dir = glue("{run_setup_folder}/processed_data/{t}")
    )
  }
  
  met_file <- glue("{baseline_folder}/metadata/met_files/met_era5_hottest_days.csv")
  download_s3_files(
    bucket    = "wri-cities-tcm",
    s3_keys   = met_file,
    local_dir = glue("{run_setup_folder}/primary_data/met_files")
  )
}

download_cool_roof_data <- function(city, aoi_name, scenario, baseline_folder, tiles){
  
  scenario_folder <- glue("city_projects/{city}/{aoi_name}/scenarios/cool-roofs/{scenario}")
  
  # Create folder
  ctcm_setup_path <- file.path("~", "CTCM_data_setup")
  template <- file.path(ctcm_setup_path, "ZZZ_template_city")
  
  # Create setup folder for new run
  run_setup_folder <- file.path(ctcm_setup_path, glue("{city}_cool-roofs_{scenario}"))
  
  # If setup folder exists, delete it to rewrite
  unlink(run_setup_folder,
         recursive = TRUE,
         force = TRUE)
  
  R.utils::copyDirectory(template, run_setup_folder, overwrite = TRUE)
  
  unlink(file.path(run_setup_folder, "primary_data", "raster_files", "tile_00001"),
         recursive = TRUE,
         force = TRUE)
  
  for (t in tiles){
    
    # copy baseline files
    baseline_tile <- glue("{baseline_folder}/{t}")
    scenario_tile <- glue("{scenario_folder}/{t}")
    base_files <- c(
      # Baseline layers
      glue("{baseline_tile}/raster_files/cif_dem.tif"),
      glue("{baseline_tile}/raster_files/cif_dsm_ground_build.tif"),
      glue("{baseline_tile}/raster_files/cif_lulc.tif"),
      glue("{baseline_tile}/raster_files/cif_open_urban.tif"),
      glue("{baseline_tile}/raster_files/cif_tree_canopy.tif"),
      
      # scenario layers
      glue("{scenario_tile}/raster_files/albedo__cool-roofs__{scenario}.tif")
      
    )
    
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = base_files,
      local_dir = glue("{run_setup_folder}/primary_data/raster_files/{t}")
    )

    intermediate_files <- c(
      # intermediate layers
      glue("{baseline_tile}/processed_data/ctcm_wallaspect.tif"),
      glue("{baseline_tile}/processed_data/ctcm_wallheight.tif")
    )
    
    dir.create(glue("{run_setup_folder}/processed_data/{t}"), recursive = TRUE)
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = intermediate_files,
      local_dir = glue("{run_setup_folder}/processed_data/{t}")
    )
    
    svf_files  <- c("svf.tif","svfaveg.tif","svfE.tif","svfEaveg.tif","svfEveg.tif",
                    "svfN.tif","svfNaveg.tif","svfNveg.tif","svfS.tif","svfSaveg.tif",
                    "svfSveg.tif","svfveg.tif","svfW.tif","svfWaveg.tif","svfWveg.tif")
    svf_files  <- glue("{baseline_tile}/processed_data/ctcm_svfs/{svf_files}")
    
    dir.create(glue("{run_setup_folder}/processed_data/{t}/ctcm_svfs"), recursive = TRUE)
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = svf_files,
      local_dir = glue("{run_setup_folder}/processed_data/{t}/ctcm_svfs")
    )
    
  }
  
  met_file <- glue("{scenario_folder}/metadata/met_files/reduced_temps.csv")
  download_s3_files(
    bucket    = "wri-cities-tcm",
    s3_keys   = met_file,
    local_dir = glue("{run_setup_folder}/primary_data/met_files")
  )
}

download_shade_data <- function(city, infra, scenario, baseline_folder, scenario_folder, tiles, transmissivity){
  
  # Create folder
  ctcm_setup_path <- file.path("~", "CTCM_data_setup")
  template <- file.path(ctcm_setup_path, "ZZZ_template_city")
  
  # Create setup folder for new run
  run_setup_folder <- file.path(ctcm_setup_path, glue("{city}_{infra}_{scenario}_t{transmissivity}"))
  
  # If setup folder exists, delete it to rewrite
  unlink(run_setup_folder,
         recursive = TRUE,
         force = TRUE)
  
  R.utils::copyDirectory(template, run_setup_folder, overwrite = TRUE)
  
  unlink(file.path(run_setup_folder, "primary_data", "raster_files", "tile_00001"),
         recursive = TRUE,
         force = TRUE)
  
  for (t in tiles){
    
    # copy baseline files
    baseline_tile <- glue("{baseline_folder}/{t}")
    scenario_tile <- glue("{scenario_folder}/{t}")
    base_files <- c(
      # Baseline layers
      glue("{baseline_tile}/raster_files/cif_albedo_cloud_masked.tif"),
      glue("{baseline_tile}/raster_files/cif_dem.tif"),
      glue("{baseline_tile}/raster_files/cif_dsm_ground_build.tif"),
      glue("{baseline_tile}/raster_files/cif_lulc.tif"),
      glue("{baseline_tile}/raster_files/cif_open_urban.tif"),
      
      # scenario layers
      glue("{scenario_tile}/ccl_layers/structures-as-trees.tif")
    )
    
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = base_files,
      local_dir = glue("{run_setup_folder}/primary_data/raster_files/{t}")
    )
    
    intermediate_files <- c(
      # intermediate layers
      glue("{baseline_tile}/processed_data/ctcm_wallaspect.tif"),
      glue("{baseline_tile}/processed_data/ctcm_wallheight.tif")
    )
    
    dir.create(glue("{run_setup_folder}/processed_data/{t}"), recursive = TRUE)
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = intermediate_files,
      local_dir = glue("{run_setup_folder}/processed_data/{t}")
    )
    
    # If transmissivity = 0, reuse the SVFs from the transmissivity = 3 run.
    # These must come from the scenario, not the baseline: the baseline SVFs
    # don't include the shade structures.
    if (transmissivity == 0){
      svf_files  <- c("svf.tif","svfaveg.tif","svfE.tif","svfEaveg.tif","svfEveg.tif",
                      "svfN.tif","svfNaveg.tif","svfNveg.tif","svfS.tif","svfSaveg.tif",
                      "svfSveg.tif","svfveg.tif","svfW.tif","svfWaveg.tif","svfWveg.tif")
      
      name_t3 <- glue("{city}_{infra}_{scenario}_t3")
      svf_t3_dir <- file.path("~", "CTCM_outcome",
                              name_t3, glue("{name_t3}_{scenario}_{infra}"),
                              t, "processed_data", "ctcm_svfs")
      svf_t3_files <- file.path(svf_t3_dir, svf_files)
      svf_dir <- glue("{run_setup_folder}/processed_data/{t}/ctcm_svfs")
      
      if (all(file.exists(svf_t3_files))){
        dir.create(svf_dir, recursive = TRUE, showWarnings = FALSE)
        copied <- file.copy(from = svf_t3_files, to = svf_dir, overwrite = TRUE)
        if (!all(copied)) stop("Could not copy transmissivity = 3 SVFs for ", t)
      } else {
        # No local t3 run, so use the uploaded one (stops if it doesn't exist)
        download_s3_files(
          bucket    = "wri-cities-tcm",
          s3_keys   = glue("{scenario_tile}/processed_data/t3/ctcm_svfs/{svf_files}"),
          local_dir = svf_dir
        )
      }
    }
    
  }
  
  met_file <- glue("{baseline_folder}/metadata/met_files/met_era5_hottest_days.csv")
  download_s3_files(
    bucket    = "wri-cities-tcm",
    s3_keys   = met_file,
    local_dir = glue("{run_setup_folder}/primary_data/met_files")
  )
}

downlaod_cool_roof_tree_data <- function(city, aoi_name, scenario, baseline_folder, tiles) {
  
  # Sort infra in alphabetical order  
  combo <- tibble(
    infra = str_split(infra, "_"),
    scenario = str_split(scenario, "_")
  ) %>%
    unnest(cols = everything())|> 
    arrange(infra) 
  
  scenario_folder <- glue("city_projects/{city}/{aoi_name}/scenarios/cool-roofs_trees/{scenario}")
  
  tree_scenario <- combo |> 
    filter(infra == "trees") |> 
    pull(scenario)
  
  tree_scenario_folder <- glue("city_projects/{city}/{aoi_name}/scenarios/trees/{tree_scenario}")
  
  cool_roof_scenario <- combo |> 
    filter(infra == "cool-roofs") |> 
    pull(scenario)
  
  cool_roof_scenario_folder <- glue("city_projects/{city}/{aoi_name}/scenarios/cool-roofs/{cool_roof_scenario}")
  
  # Create folder
  ctcm_setup_path <- file.path("~", "CTCM_data_setup")
  template <- file.path(ctcm_setup_path, "ZZZ_template_city")
  
  # Create setup folder for new run
  run_setup_folder <- file.path(ctcm_setup_path, glue("{city}_cool-roofs_trees_{scenario}"))
  
  # If setup folder exists, delete it to rewrite
  unlink(run_setup_folder,
         recursive = TRUE,
         force = TRUE)
  
  R.utils::copyDirectory(template, run_setup_folder, overwrite = TRUE)
  
  unlink(file.path(run_setup_folder, "primary_data", "raster_files", "tile_00001"),
         recursive = TRUE,
         force = TRUE)
  
  for (t in tiles){
    
    # copy baseline files
    baseline_tile <- glue("{baseline_folder}/{t}")
    scenario_tile <- glue("{scenario_folder}/{t}")
    tree_scenario_tile <- glue("{tree_scenario_folder}/{t}")
      
    base_files <- c(
      # Baseline layers
      glue("{baseline_tile}/raster_files/cif_dem.tif"),
      glue("{baseline_tile}/raster_files/cif_dsm_ground_build.tif"),
      glue("{baseline_tile}/raster_files/cif_lulc.tif"),
      glue("{baseline_tile}/raster_files/cif_open_urban.tif"),
      
      # scenario layers
      glue("{scenario_tile}/raster_files/albedo__cool-roofs_trees__{scenario}.tif"),
      glue("{tree_scenario_tile}/raster_files/tree_canopy.tif")
      
    )
    
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = base_files,
      local_dir = glue("{run_setup_folder}/primary_data/raster_files/{t}")
    )
    
    intermediate_files <- c(
      # intermediate layers
      glue("{baseline_tile}/processed_data/ctcm_wallaspect.tif"),
      glue("{baseline_tile}/processed_data/ctcm_wallheight.tif")
    )
    
    dir.create(glue("{run_setup_folder}/processed_data/{t}"), recursive = TRUE)
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = intermediate_files,
      local_dir = glue("{run_setup_folder}/processed_data/{t}")
    )
    
    svf_files  <- c("svf.tif","svfaveg.tif","svfE.tif","svfEaveg.tif","svfEveg.tif",
                    "svfN.tif","svfNaveg.tif","svfNveg.tif","svfS.tif","svfSaveg.tif",
                    "svfSveg.tif","svfveg.tif","svfW.tif","svfWaveg.tif","svfWveg.tif")
    svf_files  <- glue("{tree_scenario_tile}/processed_data/ctcm_svfs/{svf_files}")
    
    dir.create(glue("{run_setup_folder}/processed_data/{t}/ctcm_svfs"), recursive = TRUE)
    download_s3_files(
      bucket    = "wri-cities-tcm",
      s3_keys   = svf_files,
      local_dir = glue("{run_setup_folder}/processed_data/{t}/ctcm_svfs")
    )
    
  }
  
  met_file <- glue("{cool_roof_scenario_folder}/metadata/met_files/reduced_temps.csv")
  download_s3_files(
    bucket    = "wri-cities-tcm",
    s3_keys   = met_file,
    local_dir = glue("{run_setup_folder}/primary_data/met_files")
  )
  
}

run_tree_CTCM <- function(city, infra, scenario, aoi_name, aoi){
  
  baseline_folder <- glue("city_projects/{city}/{aoi_name}/scenarios/baseline/baseline")
  baseline_yaml <- read_yaml(glue("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/{baseline_folder}/metadata/config_method_parameters.yml"))
  
  bbox <- st_bbox(aoi)
  crs <- st_crs(st_crs(aoi)$wkt)$epsg
  
  name <- glue("{city}_{infra}_{scenario}")
  run_setup_folder <- file.path("~", "CTCM_data_setup", name)
  
  # If there is an output folder with the same name, delete it
  results_dir <- file.path("~", "CTCM_outcome", 
                           name, glue("{name}_{scenario}_{infra}"))
  unlink(results_dir, recursive = TRUE)
  
  # Modify yaml file
  yaml_path <- file.path(run_setup_folder, "config_method_parameters.yml")
  scenario_yaml <- read_yaml(yaml_path)
  
  # Scenario
  scenario_yaml[[1]]$scenario_id <- scenario
  scenario_yaml[[1]]$infra_id <- infra
  
  # Processing AOI
  scenario_yaml[[2]]$seasonal_utc_offset <- baseline_yaml[[2]]$seasonal_utc_offset
  scenario_yaml[[2]]$city <- "None"
  scenario_yaml[[2]]$aoi_bounds$epsg_code <- crs
  
  scenario_yaml[[2]]$aoi_bounds$west <- as.integer(round(bbox[[1]]))
  scenario_yaml[[2]]$aoi_bounds$south <- as.integer(round(bbox[[2]]))
  scenario_yaml[[2]]$aoi_bounds$east <- as.integer(round(bbox[[3]]))
  scenario_yaml[[2]]$aoi_bounds$north <- as.integer(round(bbox[[4]]))
  
  scenario_yaml[[2]]$remove_mrt_buffer_for_final_output <- baseline_yaml[[2]]$remove_mrt_buffer_for_final_output
  
  # MetFiles
  scenario_yaml[[3]]$MetFiles[[1]]$filename <- "met_era5_hottest_days.csv"
  
  # CustomTiffFilenames
  scenario_yaml[[4]]$albedo_cloud_masked_tif_filename <- "cif_albedo_cloud_masked.tif"
  scenario_yaml[[4]]$dem_tif_filename <- "cif_dem.tif"
  scenario_yaml[[4]]$dsm_tif_filename <- "cif_dsm_ground_build.tif"
  scenario_yaml[[4]]$lulc_tif_filename <- "cif_lulc.tif"
  scenario_yaml[[4]]$open_urban_tif_filename <- "cif_open_urban.tif"
  scenario_yaml[[4]]$tree_canopy_tif_filename <- "tree_canopy.tif"
  
  # PreparedIntermediateFilenames
  scenario_yaml[[5]]$wall_aspect_filename <- "ctcm_wallaspect.tif"
  scenario_yaml[[5]]$wall_height_filename <- "ctcm_wallheight.tif"
  
  # MethodAttributes
  # Set sampling_local_hours as a verbatim string
  if (!is.null(scenario_yaml[[6]]$utci_output)) {
    scenario_yaml[[6]]$utci_output <- TRUE
  }
  scenario_yaml[[6]]$solweig$sampling_local_hours <- "12,15,18"
  class(scenario_yaml[[6]]$solweig$sampling_local_hours) <- "verbatim"
  
  # Define custom handler to write without quotes
  verbatim_handler <- function(x) {
    x  # return string directly with no quotes
  }
  
  # Write YAML with custom handler
  write_yaml(scenario_yaml, yaml_path, handlers = list(verbatim = verbatim_handler))
  
  # Run CTCM bat script
  library(withr)
  
  with_dir(run_setup_folder, {
    system(
      paste("printf '\\n' |", shQuote("./run_b_CTCM_processing.sh")),
      wait = TRUE
    )
  })

  # Then continue with the rest of your R script
  message("CTCM processing complete. Copying ouput files to scenario folders...")
  
  # upload_CTCM_results_to_s3(city, infra, scenario, aoi_name)
  
}

run_cool_roof_CTCM <- function(city, infra, scenario, aoi_name, aoi){
  
  baseline_folder <- glue("city_projects/{city}/{aoi_name}/scenarios/baseline/baseline")
  baseline_yaml <- read_yaml(glue("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/{baseline_folder}/metadata/config_method_parameters.yml"))
  
  bbox <- st_bbox(aoi)
  crs <- st_crs(st_crs(aoi)$wkt)$epsg
  
  name <- glue("{city}_{infra}_{scenario}")
  run_setup_folder <- file.path("~", "CTCM_data_setup", name)
  
  # If there is an output folder with the same name, delete it
  results_dir <- file.path("~", "CTCM_outcome", 
                           name, glue("{name}_{scenario}_{infra}"))
  unlink(results_dir, recursive = TRUE)
  
  # Modify yaml file
  yaml_path <- file.path(run_setup_folder, "config_method_parameters.yml")
  scenario_yaml <- read_yaml(yaml_path)
  
  # Scenario
  scenario_yaml[[1]]$scenario_id <- scenario
  scenario_yaml[[1]]$infra_id <- infra
  
  # Processing AOI
  scenario_yaml[[2]]$seasonal_utc_offset <- baseline_yaml[[2]]$seasonal_utc_offset
  scenario_yaml[[2]]$city <- "None"
  scenario_yaml[[2]]$aoi_bounds$epsg_code <- crs
  
  scenario_yaml[[2]]$aoi_bounds$west <- as.integer(round(bbox[[1]]))
  scenario_yaml[[2]]$aoi_bounds$south <- as.integer(round(bbox[[2]]))
  scenario_yaml[[2]]$aoi_bounds$east <- as.integer(round(bbox[[3]]))
  scenario_yaml[[2]]$aoi_bounds$north <- as.integer(round(bbox[[4]]))
  
  scenario_yaml[[2]]$remove_mrt_buffer_for_final_output <- baseline_yaml[[2]]$remove_mrt_buffer_for_final_output

  # MetFiles
  scenario_yaml[[3]]$MetFiles[[1]]$filename <- "reduced_temps.csv"
  
  # CustomTiffFilenames
  scenario_yaml[[4]]$albedo_cloud_masked_tif_filename <- glue("albedo__cool-roofs__{scenario}.tif")
  scenario_yaml[[4]]$dem_tif_filename <- "cif_dem.tif"
  scenario_yaml[[4]]$dsm_tif_filename <- "cif_dsm_ground_build.tif"
  scenario_yaml[[4]]$lulc_tif_filename <- "cif_lulc.tif"
  scenario_yaml[[4]]$open_urban_tif_filename <- "cif_open_urban.tif"
  scenario_yaml[[4]]$tree_canopy_tif_filename <- "cif_tree_canopy.tif"
  
  # PreparedIntermediateFilenames
  scenario_yaml[[5]]$skyview_factor_filename <- "ctcm_svfs"
  scenario_yaml[[5]]$wall_aspect_filename <- "ctcm_wallaspect.tif"
  scenario_yaml[[5]]$wall_height_filename <- "ctcm_wallheight.tif"
  
  # MethodAttributes
  # Set sampling_local_hours as a verbatim string
  if (!is.null(scenario_yaml[[6]]$output_utci)) {
    scenario_yaml[[6]]$output_utci <- TRUE
  }
  scenario_yaml[[6]]$solweig$sampling_local_hours <- "12,15,18"
  class(scenario_yaml[[6]]$solweig$sampling_local_hours) <- "verbatim"
  
  # Define custom handler to write without quotes
  verbatim_handler <- function(x) {
    x  # return string directly with no quotes
  }
  
  # Write YAML with custom handler
  write_yaml(scenario_yaml, yaml_path, handlers = list(verbatim = verbatim_handler))
  
  # Run CTCM bat script
  library(withr)
  
  with_dir(run_setup_folder, {
    system(
      paste("printf '\\n' |", shQuote("./run_b_CTCM_processing.sh")),
      wait = TRUE
    )
  })
  
  
  # Then continue with the rest of your R script
  message("CTCM processing complete. Copying ouput files to scenario folders...")
  
  # upload_CTCM_results_to_s3(city, infra, scenario, aoi_name)
  
}

run_shade_structures_CTCM <- function(city, infra, scenario, aoi_name, aoi, transmissivity){
  
  baseline_folder <- glue("city_projects/{city}/{aoi_name}/scenarios/baseline/baseline")
  baseline_yaml <- read_yaml(glue("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/{baseline_folder}/metadata/config_method_parameters.yml"))
  
  bbox <- st_bbox(aoi)
  crs <- st_crs(st_crs(aoi)$wkt)$epsg
  
  name <- glue("{city}_{infra}_{scenario}_t{transmissivity}")
  run_setup_folder <- file.path("~", "CTCM_data_setup", name)
  
  # If there is an output folder with the same name, delete it
  results_dir <- file.path("~", "CTCM_outcome", 
                           name, glue("{name}_{scenario}_{infra}_t{transmissivity}"))
  unlink(results_dir, recursive = TRUE)
  
  # Modify yaml file
  yaml_path <- file.path(run_setup_folder, "config_method_parameters.yml")
  scenario_yaml <- read_yaml(yaml_path)
  
  # Scenario
  scenario_yaml[[1]]$scenario_id <- scenario
  scenario_yaml[[1]]$infra_id <- infra
  
  # Processing AOI
  scenario_yaml[[2]]$seasonal_utc_offset <- baseline_yaml[[2]]$seasonal_utc_offset
  scenario_yaml[[2]]$city <- "None"
  scenario_yaml[[2]]$aoi_bounds$epsg_code <- crs
  
  scenario_yaml[[2]]$aoi_bounds$west <- as.integer(round(bbox[[1]]))
  scenario_yaml[[2]]$aoi_bounds$south <- as.integer(round(bbox[[2]]))
  scenario_yaml[[2]]$aoi_bounds$east <- as.integer(round(bbox[[3]]))
  scenario_yaml[[2]]$aoi_bounds$north <- as.integer(round(bbox[[4]]))
  
  scenario_yaml[[2]]$remove_mrt_buffer_for_final_output <- baseline_yaml[[2]]$remove_mrt_buffer_for_final_output
  
  # MetFiles
  scenario_yaml[[3]]$MetFiles[[1]]$filename <- "met_era5_hottest_days.csv"
  
  # CustomTiffFilenames
  scenario_yaml[[4]]$albedo_cloud_masked_tif_filename <- "cif_albedo_cloud_masked.tif"
  scenario_yaml[[4]]$dem_tif_filename <- "cif_dem.tif"
  scenario_yaml[[4]]$dsm_tif_filename <- "cif_dsm_ground_build.tif"
  scenario_yaml[[4]]$lulc_tif_filename <- "cif_lulc.tif"
  scenario_yaml[[4]]$open_urban_tif_filename <- "cif_open_urban.tif"
  scenario_yaml[[4]]$tree_canopy_tif_filename <- "structures-as-trees.tif"
  
  # PreparedIntermediateFilenames
  scenario_yaml[[5]]$wall_aspect_filename <- "ctcm_wallaspect.tif"
  scenario_yaml[[5]]$wall_height_filename <- "ctcm_wallheight.tif"
  
  # SVFs
  if (transmissivity == 0) {
    scenario_yaml[[5]]$skyview_factor_filename <- "ctcm_svfs"
  }
  
  # MethodAttributes
  # Set sampling_local_hours as a verbatim string
  scenario_yaml[[6]]$skyview_factor$transmissivity_of_light_through_vegetation <- transmissivity
  if (!is.null(scenario_yaml[[6]]$utci_output)) {
    scenario_yaml[[6]]$utci_output <- TRUE
  }
  scenario_yaml[[6]]$solweig$sampling_local_hours <- "12,15,18"
  class(scenario_yaml[[6]]$solweig$sampling_local_hours) <- "verbatim"
  
  # Define custom handler to write without quotes
  verbatim_handler <- function(x) {
    x  # return string directly with no quotes
  }
  
  # Write YAML with custom handler
  write_yaml(scenario_yaml, yaml_path, handlers = list(verbatim = verbatim_handler))
  
  # Run CTCM bat script
  library(withr)
  
  with_dir(run_setup_folder, {
    conda_bin <- file.path(Sys.getenv("HOME"), "miniconda3", "bin")
    system(
      paste(
        sprintf("PATH=%s:$PATH;", shQuote(conda_bin)),
        "printf '\\n' |",
        shQuote("./run_b_CTCM_processing.sh")
      ),
      wait = TRUE
    )
  })
  
  
  # Then continue with the rest of your R script
  message("CTCM processing complete. Copying ouput files to scenario folders...")
  
  # upload_CTCM_results_to_s3(city, infra, scenario, aoi_name, transmissivity = transmissivity)
  
}

run_cool_roof_tree_CTCM <- function(city, infra, scenario, aoi_name, aoi){
  
  baseline_folder <- glue("city_projects/{city}/{aoi_name}/scenarios/baseline/baseline")
  baseline_yaml <- read_yaml(glue("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/{baseline_folder}/metadata/config_method_parameters.yml"))
  
  bbox <- st_bbox(aoi)
  crs <- st_crs(st_crs(aoi)$wkt)$epsg
  
  name <- glue("{city}_{infra}_{scenario}")
  run_setup_folder <- file.path("~", "CTCM_data_setup", name)
  
  # If there is an output folder with the same name, delete it
  results_dir <- file.path("~", "CTCM_outcome", 
                           name, glue("{name}_{scenario}_{infra}"))
  unlink(results_dir, recursive = TRUE)
  
  # Modify yaml file
  yaml_path <- file.path(run_setup_folder, "config_method_parameters.yml")
  scenario_yaml <- read_yaml(yaml_path)
  
  # Scenario
  scenario_yaml[[1]]$scenario_id <- scenario
  scenario_yaml[[1]]$infra_id <- infra
  
  # Processing AOI
  scenario_yaml[[2]]$seasonal_utc_offset <- baseline_yaml[[2]]$seasonal_utc_offset
  scenario_yaml[[2]]$city <- "None"
  scenario_yaml[[2]]$aoi_bounds$epsg_code <- crs
  
  scenario_yaml[[2]]$aoi_bounds$west <- as.integer(round(bbox[[1]]))
  scenario_yaml[[2]]$aoi_bounds$south <- as.integer(round(bbox[[2]]))
  scenario_yaml[[2]]$aoi_bounds$east <- as.integer(round(bbox[[3]]))
  scenario_yaml[[2]]$aoi_bounds$north <- as.integer(round(bbox[[4]]))
  
  scenario_yaml[[2]]$remove_mrt_buffer_for_final_output <- baseline_yaml[[2]]$remove_mrt_buffer_for_final_output
  
  # MetFiles
  scenario_yaml[[3]]$MetFiles[[1]]$filename <- "reduced_temps.csv"
  
  # CustomTiffFilenames
  scenario_yaml[[4]]$albedo_cloud_masked_tif_filename <- glue("albedo__cool-roofs_trees__{scenario}.tif")
  scenario_yaml[[4]]$dem_tif_filename <- "cif_dem.tif"
  scenario_yaml[[4]]$dsm_tif_filename <- "cif_dsm_ground_build.tif"
  scenario_yaml[[4]]$lulc_tif_filename <- "cif_lulc.tif"
  scenario_yaml[[4]]$open_urban_tif_filename <- "cif_open_urban.tif"
  scenario_yaml[[4]]$tree_canopy_tif_filename <- "tree_canopy.tif"
  
  # PreparedIntermediateFilenames
  scenario_yaml[[5]]$skyview_factor_filename <- "ctcm_svfs"
  scenario_yaml[[5]]$wall_aspect_filename <- "ctcm_wallaspect.tif"
  scenario_yaml[[5]]$wall_height_filename <- "ctcm_wallheight.tif"
  
  # MethodAttributes
  # Set sampling_local_hours as a verbatim string
  if (!is.null(scenario_yaml[[6]]$output_utci)) {
    scenario_yaml[[6]]$output_utci <- TRUE
  }
  scenario_yaml[[6]]$solweig$sampling_local_hours <- "12,15,18"
  class(scenario_yaml[[6]]$solweig$sampling_local_hours) <- "verbatim"
  
  # Define custom handler to write without quotes
  verbatim_handler <- function(x) {
    x  # return string directly with no quotes
  }
  
  # Write YAML with custom handler
  write_yaml(scenario_yaml, yaml_path, handlers = list(verbatim = verbatim_handler))
  
  # Run CTCM bat script
  library(withr)
  
  with_dir(run_setup_folder, {
    system(
      paste("printf '\\n' |", shQuote("./run_b_CTCM_processing.sh")),
      wait = TRUE
    )
  })
  
  
  # Then continue with the rest of your R script
  message("CTCM processing complete. Copying ouput files to scenario folders...")
  
  # upload_CTCM_results_to_s3(city, infra, scenario, aoi_name)
  
}

aws_sync_or_stop <- function(from, to, quiet = FALSE) {
  args <- c("s3", "sync", shQuote(paste0(from, "/")), shQuote(to))
  if (quiet) args <- c(args, "--only-show-errors")
  
  out <- system2("aws", args, stdout = TRUE, stderr = TRUE)
  status <- attr(out, "status")
  if (is.null(status)) status <- 0L
  
  if (status != 0L) {
    msg <- paste(out, collapse = "\n")
    stop("aws s3 sync failed (status=", status, ")\nFROM: ", from, "\nTO:   ", to, "\n\n", msg)
  }
  
  invisible(TRUE)
}


upload_tcm_layers <- function(
    city,
    infra,
    scenario,
    aoi_name,
    transmissivity = NULL,
    quiet          = FALSE
) {
  
  source(here("utils", "utci.R"))
  
  # name <- glue("{city}_{infra}_{scenario}")
  # results_dir <- file.path("~", "CTCM_outcome", name, glue("{name}_{scenario}_{infra}"))
  
  if (is.null(transmissivity)){
    name <- glue("{city}_{infra}_{scenario}")
    results_dir <- file.path("~", "CTCM_outcome",
                             name, glue("{name}_{scenario}_{infra}"))
  } else {
    name <- glue("{city}_{infra}_{scenario}_t{transmissivity}")
    results_dir <- file.path("~", "CTCM_outcome",
                             name, glue("{name}_{scenario}_{infra}"))
  }
  
  if (infra %in% c("cool-roofs_trees", "trees_cool-roofs", "cool-roofs")){
    tcm_results_dir <-  "tcm_results/reduced_temps"
  } else {
    tcm_results_dir <-  "tcm_results/met_era5_hottest_days"
  }
  
  primary_dir     <-  "raster_files"
  processed_dir   <-  "processed_data"
  
  scenario_folder <- file.path("city_projects", city, aoi_name, "scenarios", infra, scenario)
  
  bucket_prefix <- glue("s3://wri-cities-tcm/city_projects/{city}/{aoi_name}/scenarios/{infra}/{scenario}")
  
  # Metadata 
  meta_dir <- file.path(results_dir, "metadata")
  
  if (dir.exists(meta_dir)) {
    aws_sync_or_stop(meta_dir, paste0(bucket_prefix, "/metadata"), quiet = quiet)
  } else if (infra != "cool-roofs") {
    # Copy from baseline if tree met file doesn't get saved
    aws_sync_or_stop(glue("s3://wri-cities-tcm/city_projects/{city}/{aoi_name}/scenarios/baseline/baseline/metadata/met_files"), paste0(bucket_prefix, "/metadata/met_files"), quiet = quiet)
  } else {
    message("  (no ", meta_dir, ", skipping)")
  }
  
  if (infra %in% c("cool-roofs_trees", "trees_cool-roofs", "cool-roofs")){
    met_file_name <- "reduced_temps.csv"
  } else {
    met_file_name <- "met_era5_hottest_days.csv"
  }
  
  met <- read_csv(
    glue("https://wri-cities-tcm.s3.us-east-1.amazonaws.com/city_projects/{city}/{aoi_name}/scenarios/{infra}/{scenario}/metadata/met_files/{met_file_name}"),
    skip = 2)
  
  year <- met$Year %>% unique()
  month <- met$Month %>% as.integer() %>% str_pad(2, pad = "0") %>% unique()
  day <- met$Day %>% as.integer() %>% str_pad(2, pad = "0") %>% unique()
  
  date_ymd <- glue("{year}-{month}-{day}")
  date_doy <- yday(date_ymd)
  
  date <- glue("{year}_{date_doy}")
  
  # Find tile directories (e.g., tile_00001/)
  tile_dirs <- list.dirs(path.expand(file.path(results_dir)),
                         recursive = TRUE, full.names = TRUE) 
  tile_dirs <- tile_dirs[grepl("tile", basename(tile_dirs))]
  
  tiles <- basename(tile_dirs)
  
  if (length(tiles) == 0) {
    stop("No tile directories found in ", tcm_results_dir)
  }
  
  for (tile in tiles) {
    
    message("Processing tile: ", tile)
    
    tile_dir <- file.path(results_dir, tile, tcm_results_dir)
    
    # Upload tcm tile
    if (is.null(transmissivity)) {
      
      aws_sync_or_stop(tile_dir, 
                       paste0(bucket_prefix, "/", tile, "/", tcm_results_dir), 
                       quiet = quiet)
    } else {
      
      aws_sync_or_stop(tile_dir, 
                       paste0(bucket_prefix, "/", tile, "/", tcm_results_dir, "/t", transmissivity), 
                       quiet = quiet)
      
    }
    
    
    # Upload processed data tile if infra is not cool roofs
    if (! infra == "cool-roofs") {
      
      if (is.null(transmissivity)) {
        
        aws_sync_or_stop(file.path(results_dir, tile, processed_dir),
                         paste0(bucket_prefix, "/", tile, "/", processed_dir),
                         quiet = quiet)
      } else {
        aws_sync_or_stop(file.path(results_dir, tile, processed_dir),
                         paste0(bucket_prefix, "/", tile, "/", processed_dir, "/t", transmissivity),
                         quiet = quiet)
        
      }
    }

    files <- list.files(tile_dir, recursive = TRUE, full.names = FALSE)
    
    has_utci <- any(grepl("utci", files, ignore.case = TRUE))
    
    if (!has_utci){
      
      tile_files <- list.files(
        tile_dir,
        pattern = "\\.tif$",
        recursive = TRUE,
        full.names = TRUE
      )
      
      mrt_files <- tile_files[grepl("mrt", tile_files, ignore.case = TRUE)]
      
      for (f in mrt_files){
        
        time <- sub(".*_(\\d+)D\\.tif$", "\\1", f)
        mrt <- rast_retry(f)
        utci <- create_utci(mrt, time, met)
        utci_class <- utci_risk_cat(utci)
        
        out_path <- glue("wri-cities-tcm/{scenario_folder}/{tile}/{tcm_results_dir}/UTCI_{date}_{time}D.tif")
        write_s3(utci, out_path)
        
        out_path2 <- glue("wri-cities-tcm/{scenario_folder}/{tile}/{tcm_results_dir}/UTCIcat_{date}_{time}D.tif")
        write_s3(utci_class, out_path2)
        
      }
      
    }
    
    message("")
  }
  
  invisible(TRUE)
}
