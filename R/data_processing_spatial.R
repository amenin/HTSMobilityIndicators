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
            code = as.character(code),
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
#' @param config Configuration containing spatial layer definitions and
#'   output paths.
#' @param partition Name of the spatial layer in `config$spatial_layers`, or
#'   a legacy path from `config$shapefile_paths`.
#'
#' @return Saves an intermediate RDS file containing polygon identifiers
#'   and surface areas.
#' @export
processSpatialPartition <- function(config, partition) {

    layer <- getSpatialLayerConfig(config, partition)

    message("Reading shapefile: ", layer$path)

    sf <- st_read(layer$path, stringsAsFactors = FALSE)

    rename_args <- c(
        if (!is.null(layer$code_column)) {
            rlang::set_names(layer$code_column, "code")
        },
        if (!is.null(layer$name_column)) {
            rlang::set_names(layer$name_column, "name")
        }
    )

    if (length(rename_args) > 0) {
        sf <- sf %>%
            dplyr::rename(!!!rename_args)
    }

    print(head(sf, 10))

    sf <- repairSpatialGeometries(sf)

    area_crs <- config$area_crs
    if (is.null(area_crs)) {
        area_crs <- 2154
    }
    areas <- calculateSpatialAreas(sf, crs = area_crs)

    saveIntermediateFile(
        areas,
        config,
        paste0(layer$output_name, "_surface")
    )
}

#' Process all configured spatial partitions
#'
#' Iterates over configured spatial layers, or legacy shapefile paths, and
#' processes each layer individually.
#'
#' @param config Configuration containing spatial layer definitions and
#'   output paths.
#'
#' @return Processes and saves the spatial properties of all configured
#'   partitions as intermediate RDS files.
#' @export
processSpatialPartitions <- function(config) {
  if (!is.null(config$spatial_layers)) {
    for (partition in names(config$spatial_layers)) {
      processSpatialPartition(config, partition)
    }
  } else {
    for (partition_path in config$shapefile_paths) {
      processSpatialPartition(config, partition_path)
    }
  }
}
