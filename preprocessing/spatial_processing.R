#--------------------------------------------
# PROCESS SPATIAL PARTITIONS (Shapefiles)
# For each territorial partition defined in config, we:
#   1. Load the shapefile
#   2. Validate and repair geometries
#   3. Calculate centroids and geographic properties
#   4. Save results as RDS files for use in indicator calculation
#--------------------------------------------

getSamplePoints <- function(points, sf) {
  # Generate random points within each spatial location (polygon)
  # Used for OD (Origin-Destination) partitions to get sample coordinates within each zone
  # This helps with visualization and spatial analysis
  #
  # Args:
  #   points: number of sample points to generate per polygon
  #   sf: simple features object containing polygon geometries
  #
  # Returns: tibble with columns (name, code, index, lat, long) for all generated points
  
  sample <- apply(sf, 1, function(x){
    # For each polygon in the shapefile
    points <- st_sample(x$geometry, size = points, exact = TRUE)
    tbl <- tibble(name = as.character(), code = as.numeric(), index = as.numeric(), lat = as.numeric(), long = as.numeric())
    for (p in points){
      coord <- st_coordinates(p)
      tbl <- add_row(tbl, name = x$name, code = x$code, index = nrow(tbl), lat = coord[2], long = coord[1])
    }
    tbl
  })
  
  # Combine all sample points from all polygons into one table
  points <- tibble(name = as.character(), code = as.numeric(), index = as.numeric(), lat = as.numeric(), long = as.numeric())
  for (l in sample){
    points <- bind_rows(points, as.data.frame(l))
  }
  return(points)
}


processSpatialPartition <- function(config, partition_path) {
  file_path <- getShapeFilePath(config, partition_path)
  
  # Extract meaningful name from filename (without .shp extension)
  # e.g., "map/grenoble/OD_sectors.shp" -> "OD_sectors"
  # This name is used in output file naming
  file_name <- basename(file_path)
  partition_name <- tools::file_path_sans_ext(file_name)
  
  print(paste('Reading shapefile from ', file_path))
  
  # Load shapefile and transform to WGS84 (lon/lat) coordinate system
  # Required for centroid calculation and geographic analysis
  sf <- st_read(file_path, stringsAsFactors = FALSE) %>%
    st_transform("+proj=longlat +ellps=GRS80")
  
  # Disable S2 (spherical geometry) for centroid calculation
  # S2 has strict topology validation that can fail on some real-world shapefiles
  # Switching to planar (2D) geometry makes the calculation more robust
  sf_use_s2(FALSE)
  
  # Validate and repair invalid geometries using multiple strategies
  # Many real-world shapefiles have topological issues that need correction
  print('Validating and repairing geometries...')
  if (!all(st_is_valid(sf))) {
    invalid_count <- sum(!st_is_valid(sf))
    print(paste('  Found', invalid_count, 'invalid geometries, attempting repair...'))
    
    # First try st_make_valid: standard GEOS repair function
    sf <- st_make_valid(sf)
    
    # If still invalid after st_make_valid, use st_buffer with zero distance
    # This creates a small buffer and removes it, which often fixes self-intersecting polygons
    if (!all(st_is_valid(sf))) {
      print('  Using st_buffer(0) for additional repair...')
      sf <- st_buffer(sf, 0)
    }
    
    # Check if repair was successful
    final_invalid <- sum(!st_is_valid(sf))
    if (final_invalid == 0) {
      print(paste('  ✓ All geometries repaired successfully'))
    } else {
      print(paste('  ⚠ Warning:', final_invalid, 'geometries still invalid but continuing...'))
    }
  }
  
  st <- sf %>% select(code, name)
  
  print('Computing centroids for each shape...')
  # Calculate center point of each polygon
  # Used for spatial weighting and location representation
  centroids <- st_centroid(sf, byid = TRUE)
  coords <- as_tibble(st_coordinates(centroids$geometry))
  centroids$lat <- coords$Y
  centroids$long <- coords$X
  st_geometry(centroids) <- NULL
  
  # SAVE: Centroids for each partition
  # RDS format preserves R data structure with full precision
  # These centroids are used in spatial weighting calculations
  output_path <- getOutputFilePath(config, paste0(partition_name, '_centroids.rds'), 'intermediate')
  saveRDS(centroids, output_path)
  print(paste('File saved as', output_path))
  
  # For OD (Origin-Destination) partitions, generate sample points inside each zone
  # These are used for visualization and analysis of origin/destination patterns
  if (grepl("OD", partition_name, ignore.case = TRUE)) {
    print('Generating points per activity inside each shape...')
    points <- getSamplePoints(6, sf)
    # SAVE: Sample points for OD partition
    # 6 points per zone, used for origin-destination flow analysis
    output_path <- getOutputFilePath(config, paste0(partition_name, '_points.rds'), 'intermediate')
    saveRDS(points, output_path)
    print(paste('File saved as', output_path))
  }
  
  print('Computing area of each shape...')
  # Calculate surface area of each polygon in both square meters and square kilometers
  # Used to calculate population density (people per sq km) in indicator calculations
  sf <- sf %>% mutate(sqm = st_area(sf), sqkm = sqm / 1000000) %>%
    select(code, name, sqm, sqkm)
  st_geometry(sf) <- NULL
  
  # SAVE: Surface area for each partition
  # RDS format preserves numeric values with full precision
  # Critical for density calculations: density = count / area (sqkm)
  output_path <- getOutputFilePath(config, paste0(partition_name, '_surface.rds'), 'intermediate')
  saveRDS(sf, output_path)
  print(paste('File saved as', output_path))
}

# Exposed function to process all configured partitions at once
processSpatialPartitions <- function(config) {
  for (partition_path in config$shapefile_paths) {
    processSpatialPartition(config, partition_path)
  }
}