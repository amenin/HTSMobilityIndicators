#' Validate and repair spatial geometries
#'
#' Checks polygon geometries for validity and attempts to repair
#' invalid geometries using st_make_valid() and, if necessary,
#' st_buffer(0).
#'
#' @param sf Simple features object containing spatial geometries.
#'
#' @return Simple features object with validated or repaired geometries.
#' @export
repairSpatialGeometries <- function(sf) {
    message("Validating geometries...")

    invalid <- !st_is_valid(sf)

    if (!any(invalid, na.rm = TRUE)) {
        message("All geometries are valid.")
        return(sf)
    }

    invalid_count <- sum(invalid, na.rm = TRUE)
    message("Found ", invalid_count, " invalid geometries. Attempting repair...")

    original_crs <- sf::st_crs(sf)

    # Use a projected CRS for geometry operations
    if (sf::st_is_longlat(sf)) {
        sf <- sf::st_transform(sf, 32631)
    }

    # Repair geometries using GEOS
    sf <- sf::st_make_valid(sf)

    # Check whether repair was successful
    final_invalid <- sum(!sf::st_is_valid(sf), na.rm = TRUE)

    if (final_invalid > 0) {
        warning(final_invalid, " geometries remain invalid.")
    } else {
        message("All geometries successfully repaired.")
    }

    # Restore original CRS
    sf <- sf::st_transform(sf, original_crs)

    return(sf)
}

#' Calculate spatial partition surface areas
#'
#' Transforms geometries to a projected coordinate reference system
#' and calculates polygon areas in square meters and square kilometers.
#'
#' @param sf Simple features object containing polygon geometries.
#' @param crs Projected coordinate reference system used for area
#'   calculation. Defaults to EPSG:2154 (Lambert-93).
#'
#' @return A data frame containing polygon identifiers (`code`, `name`)
#'   and surface areas (`sqm`, `sqkm`).
#' 
#' @note EPSG:2154 is suitable for metropolitan France. For other
#'   territories, provide an appropriate projected CRS. The CRS can
#'   be configured through the YAML configuration file.
#' @export 
calculateSpatialAreas <- function(sf, crs = 2154) {

    sf <- st_transform(sf, crs)

    sf %>%
        mutate(
            sqm = as.numeric(st_area(geometry)),
            sqkm = sqm / 1e6
        ) %>%
        st_drop_geometry() %>%
        select(code, name, sqm, sqkm)
}

#' Process a spatial partition shapefile
#'
#' Loads a shapefile, repairs invalid geometries, calculates polygon
#' surface areas and saves the results as an intermediate RDS file.
#'
#' @param config Configuration containing shapefile and output paths.
#' @param partition_path Path identifying the shapefile to process,
#'   relative to the configured shape directory.
#'
#' @return Saves an intermediate RDS file containing polygon identifiers
#'   and surface areas.
#' @export
processSpatialPartition <- function(config, partition_path) {

    file_path <- getShapeFilePath(config, partition_path)
    partition_name <- tools::file_path_sans_ext(basename(file_path))

    message("Reading shapefile: ", file_path)

    sf <- st_read(file_path, stringsAsFactors = FALSE)

    sf <- repairSpatialGeometries(sf)

    areas <- calculateSpatialAreas(sf)

    saveIntermediateFile(
        areas,
        config,
        paste0(partition_name, "_surface")
    )
}

#' Process all configured spatial partitions
#'
#' Iterates over the shapefile paths defined in the configuration
#' and processes each spatial partition individually.
#'
#' @param config Configuration containing shapefile paths and output paths.
#'
#' @return Processes and saves the spatial properties of all configured
#'   partitions as intermediate RDS files.
#' @export
processSpatialPartitions <- function(config) {
  for (partition_path in config$shapefile_paths) {
    processSpatialPartition(config, partition_path)
  }
}