# Buildings ----------------------------------------------------------------

# Cut buildings (a TRUE/FALSE raster) out of a park. No rows if nothing is left.
remove_buildings <- function(park, buildings) {
  footprints <- crop(buildings, vect(park), snap = "out") %>% 
    subst(0, NA) %>% 
    as.polygons() %>% 
    st_as_sf() %>% 
    st_geometry()
  
  if (length(footprints) == 0) return(park)
  
  st_agr(park) <- "constant"
  open_ground <- st_difference(park, st_transform(st_union(footprints), st_crs(park)))
  open_ground[!st_is_empty(open_ground), ]
}

# 1 where a square structure centered on the pixel would not touch a building, else 0
clear_of_buildings <- function(buildings, structure_size) {
  reach <- ceiling(structure_size / 2 / res(buildings)[1] - 0.5)
  touches <- focal(buildings * 1, w = 2 * reach + 1, fun = "max", na.rm = TRUE)
  (touches == 0) * 1
}

# Function to generate the 5x5 meter squares only in valid raster areas
# clear_raster: see clear_of_buildings()
generate_squares_in_valid_area <- function(park, unshaded_raster, structure_size, shade_pct, spacing,
                                           clear_raster = unshaded_raster * 0 + 1) {
  
  # Mask the unshaded raster by the park boundary to get valid placement areas
  park_raster_mask <- mask(crop(unshaded_raster, park), vect(park)) %>% 
    subst(0, NA) 
  
  park_valid_polygon <- park_raster_mask %>% 
    as.polygons() %>% 
    st_as_sf()

  # get pixels where shade could go
  
  # Buffer the park inward to exclude points where the structure will overhang
  # the park boundary
  inner_buffer <- st_buffer(park, dist = -structure_size / 2)
  
  # Safely check if buffer exists before filtering
  if (nrow(inner_buffer) == 0 || all(st_is_empty(inner_buffer))) {
    warning("Inner buffer is empty; no points retained.")
  } else {
    park_pixel_pts <- park_raster_mask %>%
      as.points(na.rm = TRUE) %>%
      st_as_sf() %>%
      mutate(pt_id = row_number()) %>%
      filter(st_within(geometry, inner_buffer, sparse = FALSE)[, 1]) %>%
      filter(terra::extract(clear_raster, vect(.), ID = FALSE)[, 1] == 1)
  }
  

  if (!exists("park_pixel_pts")) {
    return(NULL)
  }
  
  # Step 4: Calculate the target area (25% of the park area)
  # 0.25 - current shaded percent * unshaded area
  target_area <- (shade_pct - park$shaded_pct) * park$area_sqm
  
  # Create an empty list to store valid points and squares
  squares <- st_sf(geometry = st_sfc(), crs = st_crs(park))
  total_square_area <- 0
  park_pixel_pts2 <- park_pixel_pts
  restart_counter <- 0  # Initialize a counter for restarts
  
  while (total_square_area < target_area) {

    # Randomly sample from park pixels
    if (nrow(park_pixel_pts2) > 0){
      
      rand_point <- park_pixel_pts2 %>% 
        sample_n(1)
      
      # print(paste0("rand point ", rand_point$pt_id))
      
      park_pixel_pts2 <- park_pixel_pts2 %>% 
        filter(pt_id != rand_point$pt_id)
      
      rand_square <- rand_point %>% 
        st_buffer((structure_size/2), endCapStyle = 'SQUARE', joinStyle = 'MITRE') %>% 
        mutate(park_id = park$park_id)
      
      if (nrow(squares) == 0 || sum(st_is_within_distance(rand_square, squares, spacing, sparse = FALSE)) == 0 & st_contains(park_valid_polygon, rand_square, sparse = FALSE)) {
        
        squares <- bind_rows(squares, rand_square)
        
        # Update the total area covered
        total_square_area <- sum(sapply(squares$geometry, st_area))
        print(total_square_area)
        
      } 
    } else {
      if (total_square_area < target_area) {
        # If there are 3 restarts, 
        if (restart_counter >= 3) {
          print(paste0("Maxed out at ", nrow(squares)))
          return(squares)
        }
        # Reset park_pixel_pts2 to start over and try again
        print("No more points available. Restarting...")
        
        squares <- st_sf(geometry = st_sfc(), crs = st_crs(park))
        total_square_area <- 0
        park_pixel_pts2 <- park_pixel_pts
        
        restart_counter <- restart_counter + 1  # Increment the restart counter
        
        
        
        next  # Restart the loop from the top
      }
    }
    
  }
  
  return(squares)  # Return union of all squares as a multipolygon
}



# Accessibility (large parks) ---------------------------------------------

# Function to generate the 5x5 meter squares only in valid raster areas
# unshaded, not a pitch, and clear of buildings (clear_raster: see clear_of_buildings())
shade_dist_area <- function(park, unshaded_raster, min_shade_area, max_dist_to_shade, structure_size, spacing,
                            clear_raster = unshaded_raster * 0 + 1) {
  # Mask and crop the unshaded raster to the park boundary
  park_raster_mask <- mask(crop(unshaded_raster, park), vect(park)) > 0
  
  # Buffer the park inward to exclude points where the structure will overhang
  # the park boundary
  inner_buffer <- st_buffer(park, dist = -structure_size / 2)
  
  # Safely check if buffer exists before filtering
  if (nrow(inner_buffer) == 0 || all(st_is_empty(inner_buffer))) {
    warning("Inner buffer is empty; no points retained.")
  } else {
    # Generate points for unshaded areas
    park_pixel_pts <- subst(park_raster_mask, 0, NA) %>% 
      as.points(na.rm = TRUE) %>% 
      st_as_sf() %>% 
      mutate(pt_id = row_number(), include = lengths(st_within(geometry, park)) > 0) %>% 
      filter(include == TRUE)
  }
  
  if (nrow(park_pixel_pts) == 0) {
    return(st_sf(geometry = st_sfc(), crs = st_crs(park)))
  }
  
  # Identify contiguous shade areas and filter by minimum shade area threshold
  shade_areas <- (1 - park_raster_mask) %>% 
    patches(directions = 4, zeroAsNA = TRUE) %>% 
    as.polygons() %>% 
    st_as_sf() %>% 
    mutate(area_sqm = as.numeric(units::set_units(st_area(geometry), "m^2")),
           park_id = park$park_id) %>% 
    filter(area_sqm >= min_shade_area)
  
  # Compute distance to the nearest shade area or park boundary
  shaded_raster <- 1 - unshaded_raster
  shaded_raster <- subst(shaded_raster, 0, NA)
  
  if (nrow(shade_areas) == 0) {
    # no shade areas -> distance raster should be all NA (within park mask)
    dist_to_shade_area <- distance(shaded_raster) %>% mask(park)
    
  } else {
    shade_area_raster <- rasterize(vect(shade_areas), shaded_raster, field = 1, background = NA)
    
    dist_to_shade_area <- distance(shade_area_raster)
    
    dist_to_shade_area <- ifel(is.na(shaded_raster), dist_to_shade_area, NA) %>% 
      mask(park)
  }
  
  # Only look at spots where a structure fits
  dist_to_shade_area <- mask(dist_to_shade_area, crop(clear_raster, dist_to_shade_area), maskvalues = 0)
  shade_dist <- global(dist_to_shade_area, "max", na.rm = TRUE)[1, 1]
  
  # shade_dist <- if (nrow(shade_areas) != 0) {
  #   distance(shaded_raster, shade_areas) %>% mask(vect(park))
  # } else {
  #   distance(shaded_raster) %>% mask(vect(park))
  # }
  
  # Compute minimum distances between shade areas
  # compute_min_shade_dist <- function(shade_areas) {
  #   if (nrow(shade_areas) == 0) return(Inf)
  #   # min_distances <- sapply(1:nrow(shade_areas), function(i) {
  #   #   other_polygons <- shade_areas[-i, ]
  #   #   min(st_distance(shade_areas[i, ], other_polygons))
  #   # })
  #   min_distances <- cover(shade_dist_raster, shade_areas)
  #   return(max(min_distances))
  # }
  # 
  # min_shade_dist <- compute_min_shade_dist(shade_areas)
  
  # Create an empty sf object for new shade structures
  squares <- st_sf(geometry = st_sfc(), crs = st_crs(park))
  
  # Add shade structures if necessary
  while (!is.na(shade_dist) && (nrow(shade_areas) == 0 || shade_dist > max_dist_to_shade)) {
    # Identify the most distant areas from shade
    max_dist_rast <- dist_to_shade_area > quantile(values(dist_to_shade_area), 0.95, na.rm = TRUE)
    shade_pt <- subst(max_dist_rast, 0, NA) %>% 
      as.points(na.rm = TRUE) %>% 
      st_as_sf() %>% 
      sample_n(1)
    
    # Create a square shade structure around the selected point
    shade_square <- shade_pt %>% 
      st_buffer((structure_size / 2), endCapStyle = 'SQUARE', joinStyle = 'MITRE') %>% 
      mutate(park_id = park$park_id)
    
    squares <- bind_rows(squares, shade_square)
    shade_areas <- bind_rows(shade_areas, squares)
    
    sq_rast <- rasterize(shade_square, dist_to_shade_area, field = 1, background = NA)
    
    # Update shade areas and recalculate distances
    shaded_raster <- cover(shaded_raster, sq_rast) 
    
    shade_area_raster <- rasterize(vect(shade_areas), shaded_raster, field = 1, background = NA)
    dist_to_shade_area <- distance(shade_area_raster)
    dist_to_shade_area <- ifel(is.na(shaded_raster), dist_to_shade_area, NA) %>% 
      mask(park) %>% 
      mask(crop(clear_raster, shaded_raster), maskvalues = 0)
    
    shade_dist <- global(dist_to_shade_area, "max", na.rm = TRUE)[1, 1]
  }
  
  return(squares)
}



