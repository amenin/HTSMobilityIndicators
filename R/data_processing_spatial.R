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

#' Derive a spatial correspondence between adjacent hierarchy levels
#'
#' Returns the distinct code pairs for polygons that intersect.
#'
#' @param small_sf Lower-level spatial layer.
#' @param large_sf Next higher-level spatial layer.
#' @param small_code Code column in `small_sf`.
#' @param large_code Code column in `large_sf`.
#' @param crs Projected CRS used for the overlay.
#'
#' @return A data frame with `small_id` and `large_id` columns.
#' @keywords internal
deriveSpatialCorrespondence <- function(
    small_sf,
    large_sf,
    small_code,
    large_code,
    crs = 2154
) {
    small_sf <- small_sf %>%
        sf::st_transform(crs) %>%
        sf::st_make_valid()
    large_sf <- large_sf %>%
        sf::st_transform(crs) %>%
        sf::st_make_valid()

    sf::st_intersection(
        small_sf %>%
            dplyr::select(dplyr::all_of(small_code)) %>%
            dplyr::rename(small_id = dplyr::all_of(small_code)),
        large_sf %>%
            dplyr::select(dplyr::all_of(large_code)) %>%
            dplyr::rename(large_id = dplyr::all_of(large_code))
    ) %>%
        sf::st_drop_geometry() %>%
        dplyr::distinct() %>%
        dplyr::mutate(
            small_id = as.character(small_id),
            large_id = as.character(large_id)
        )
}

#' Build the spatial reference from configured hierarchy layers
#'
#' @param config Dataset configuration with ordered `spatial_hierarchy` and
#'   matching shapefiles in `spatial_layers`.
#' @param save_intermediate Whether to save the generated reference as an
#'   intermediate RDS file for downstream processing.
#'
#' @return A data frame mapping fine-zone codes through the configured hierarchy.
#' @export
deriveSpaceReference <- function(config, save_intermediate = TRUE) {
    required_layers <- c("residential_zones", "pulling_sectors")
    hierarchy <- as.character(unlist(config$spatial_hierarchy, use.names = FALSE))
    reference_layers <- config$spatial_layers
    missing_required <- setdiff(required_layers, hierarchy)
    if (length(missing_required) > 0 || length(hierarchy) < 2) {
        stop(
            "spatial_hierarchy must begin with 'residential_zones' and 'pulling_sectors'.",
            call. = FALSE
        )
    }
    if (anyDuplicated(hierarchy)) {
        stop(
            "spatial_hierarchy cannot contain duplicate partition names.",
            call. = FALSE
        )
    }
    missing_layers <- setdiff(hierarchy, names(reference_layers))
    extra_layers <- setdiff(names(reference_layers), hierarchy)
    if (length(missing_layers) > 0 || length(extra_layers) > 0) {
        stop(
            "spatial_hierarchy must list every spatial_layers entry exactly once.",
            call. = FALSE
        )
    }

    layers <- stats::setNames(lapply(hierarchy, function(partition) {
        layer <- reference_layers[[partition]]
        if (is.null(layer$path) || is.null(layer$code_column) || is.null(layer$name_column)) {
            stop(
                "Spatial layer '", partition,
                "' must configure 'code_column' and 'name_column'.",
                call. = FALSE
            )
        }
        if (!file.exists(layer$path)) {
            stop("Shapefile not found: ", layer$path, call. = FALSE)
        }
        sf::st_read(layer$path, quiet = TRUE)
    }), hierarchy)

    crs <- config$area_crs
    if (is.null(crs)) crs <- 2154

    get_code_column <- function(partition) reference_layers[[partition]]$code_column
    derive_pair <- function(small_partition, large_partition) {
        pair <- deriveSpatialCorrespondence(
            layers[[small_partition]],
            layers[[large_partition]],
            get_code_column(small_partition),
            get_code_column(large_partition),
            crs
        )
        names(pair) <- c(small_partition, large_partition)
        pair
    }

    space_ref <- derive_pair(hierarchy[[1]], hierarchy[[2]])
    if (length(hierarchy) > 2) {
        for (i in seq.int(3, length(hierarchy))) {
            previous_partition <- hierarchy[[i - 1]]
            next_partition <- hierarchy[[i]]
            space_ref <- space_ref %>%
                dplyr::inner_join(
                    derive_pair(previous_partition, next_partition),
                    by = previous_partition
                )
        }
    }
    space_ref <- space_ref %>%
        dplyr::distinct() %>%
        dplyr::select(dplyr::all_of(hierarchy))

    if (save_intermediate) {
        saveIntermediateFile(space_ref, config, "space_ref")
    }

    space_ref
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

    sf <- repairSpatialGeometries(sf)

    area_crs <- config$area_crs
    if (is.null(area_crs)) {
        area_crs <- 2154
    }
    areas <- calculateSpatialAreas(sf, crs = area_crs)

    saveIntermediateFile(
        areas,
        config,
        paste0(layer$partition, "_surface")
    )

    saveAsGeoJSON(
        sf,
        config,
        paste0(layer$partition, "_territorial_partition")
    )
}

#' Process all configured spatial partitions
#'
#' Derives the spatial reference from the configured hierarchy, then calculates
#' areas for indicator partitions.
#'
#' @param config Configuration containing spatial layer definitions and
#'   output paths.
#'
#' @return Saves the spatial reference and indicator-partition areas as
#'   intermediate RDS files.
#' @export
processSpatialPartitions <- function(config) {
  deriveSpaceReference(config, save_intermediate = TRUE)

  for (partition in getSpatialPartitions(config)) {
    processSpatialPartition(config, partition)
  }
}
