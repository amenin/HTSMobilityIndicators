#' Load an HTS dataset configuration
#'
#' Reads a YAML configuration file and returns its contents as an R list.
#'
#' @param config_path Character string. Path to the YAML configuration file.
#'
#' @return A list containing the dataset configuration.
#'
#' @details
#' Loads the `yaml` package if necessary. Prints the configuration path
#' and dataset name after successful loading.
#'
#' @seealso [validateConfig()]
#' @export
loadConfig <- function(config_path) {
  
  if (!file.exists(config_path)) {
    stop(paste("Configuration file not found:", config_path))
  }
  
  config <- yaml::read_yaml(config_path)
  print(paste("Configuration loaded from:", config_path))
  print(paste("Dataset:", config$dataset$name))
  
  return(config)
}

#' Validate an HTS dataset configuration
#'
#' Checks that the configuration contains the required sections and
#' fields for processing an HTS dataset.
#'
#' @param config A configuration list, typically returned by [loadConfig()].
#'
#' @return Logical. Returns `TRUE` if validation succeeds.
#'   Stops with an informative error if required sections or fields
#'   are missing.
#'
#' @details
#' Checks the presence of:
#' \itemize{
#'   \item Dataset information (`name`, `area`).
#'   \item Required paths (`input`, `intermediate`, `output`, `shape`,
#'   `traminer`).
#'   \item Input file configurations (`trips`, `households`, `persons`,
#'   `legs`).
#'   \item Reference file configurations (`socio_demographics`,
#'   `activities`, `transport_modes`). Spatial reference data is derived
#'   from the configured spatial layers.
#'   \item Source spatial layers and indicator spatial partitions.
#'   \item Variable mappings.
#' }
#'
#' @seealso [loadConfig()]
#' @export
validateConfig <- function(config) {
  
  # Check required top-level keys
  required_keys <- c(
    'dataset', 'data_path', 'input_files', 'reference_files',
    'spatial_layers', 'spatial_hierarchy', 'indicators_spatial_partitions'
  )
  missing_keys <- setdiff(required_keys, names(config))
  if (length(missing_keys) > 0) {
    stop(paste("Missing configuration sections:", paste(missing_keys, collapse=", ")))
  }

  if (!is.null(config$spatial_layers)) {
    layer_names <- names(config$spatial_layers)
    if (is.null(layer_names) || any(!nzchar(layer_names))) {
      stop("Each entry in 'spatial_layers' must be named after its partition.")
    }

    for (layer_name in layer_names) {
      layer <- config$spatial_layers[[layer_name]]
      required_layer_fields <- c("path", "code_column", "name_column")
      missing_layer_fields <- setdiff(required_layer_fields, names(layer))
      if (length(missing_layer_fields) > 0) {
        stop(
          "Spatial layer '", layer_name, "' is missing: ",
          paste(missing_layer_fields, collapse = ", ")
        )
      }
    }
  }

  hierarchy <- as.character(unlist(config$spatial_hierarchy, use.names = FALSE))
  indicator_partitions <- as.character(unlist(
    config$indicators_spatial_partitions,
    use.names = FALSE
  ))
  if (length(hierarchy) < 2 || !identical(hierarchy[1:2], c("residential_zones", "pulling_sectors"))) {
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
  if (!setequal(hierarchy, names(config$spatial_layers))) {
    stop(
      "spatial_hierarchy must list every spatial_layers entry exactly once.",
      call. = FALSE
    )
  }

  invalid_indicator_partitions <- setdiff(indicator_partitions, hierarchy[-1])
  if (length(indicator_partitions) == 0) {
    stop("Configure at least one indicators_spatial_partitions entry.", call. = FALSE)
  }
  if (length(invalid_indicator_partitions) > 0) {
    stop(
      "Unknown indicators_spatial_partitions: ",
      paste(invalid_indicator_partitions, collapse = ", "),
      call. = FALSE
    )
  }
  
  # Check required dataset identification fields
  dataset <- config$dataset

  if (is.null(dataset)) {
      stop("Configuration must include a dataset section.")
  }

  has_custom_id <- !is.null(dataset$custom_id) &&
      nzchar(trimws(as.character(dataset$custom_id)))

  has_name_year <- !is.null(dataset$name) &&
      nzchar(trimws(as.character(dataset$name))) &&
      !is.null(dataset$year) &&
      length(dataset$year) == 1 &&
      !is.na(dataset$year)

  if (!has_custom_id && !has_name_year) {
      stop(
          "Dataset identification requires either 'dataset.custom_id' ",
          "or both 'dataset.name' and 'dataset.year'.",
          call. = FALSE
      )
  }
  
  # Check required input files (English names)
  required_files <- c('trips', 'households', 'persons', 'legs')
  missing_files <- setdiff(required_files, names(config$input_files))
  if (length(missing_files) > 0) {
    stop(paste("Missing input file configurations:", paste(missing_files, collapse=", ")))
  }
  
  # Check required reference files (variables_mapping is now in YAML config section)
  required_refs <- c('socio_demographics', 'activities', 'transport_modes')
  missing_refs <- setdiff(required_refs, names(config$reference_files))
  if (length(missing_refs) > 0) {
    stop(paste("Missing reference file configurations:", paste(missing_refs, collapse=", ")))
  }
  
  # Check required variables_mapping section
  if (!('variables_mapping' %in% names(config))) {
    stop("Missing variables_mapping configuration section")
  }
  
  # Validate reference file schemas
  validateReferenceFiles(config)


  print("Configuration validation passed")
  return(TRUE)
}

validateReferenceFiles <- function(config) {

    for (ref_type in setdiff(names(config$reference_files), "space")) {

        file_path <- getReferenceFilePath(config, ref_type)

        value_column <- getReferenceValueColumn(config, ref_type)
        expected_columns <- getExpectedReferenceColumns(
            ref_type,
            config,
            value_column
        )

        actual_columns <- names(
            utils::read.csv(
                file_path,
                nrows = 0,
                check.names = FALSE
            )
        )

        missing_columns <- setdiff(expected_columns, actual_columns)

        if (length(missing_columns) > 0) {
            stop(
                "Invalid reference file '", ref_type, "': ",
                "missing expected columns: ",
                paste(missing_columns, collapse = ", "),
                ". File: ", file_path
            )
        }
    }

    invisible(TRUE)
}

getExpectedReferenceColumns <- function(ref_type, config = NULL, value_column) {

    switch(
        ref_type,
        socio_demographics = c(
            "variable",
            "original_value",
            value_column
        ),
        activities = c("code", value_column),
        transport_modes = c("code", value_column),
        space = as.character(unlist(config$spatial_hierarchy, use.names = FALSE)),
        stop("Unknown reference type: ", ref_type)
    )
}

#' Get the path to a reference file
#'
#' Retrieves the configured path to a reference file and checks that
#' the file exists.
#'
#' @param config A configuration list.
#' @param ref_type Reference type: `space`, `socio_demographics`,
#'   `activities`, or `transport_modes`.
#'
#' @return Character string containing the path to the reference file.
#'
#' @details
#' Reference file paths are interpreted relative to the project root.
#' The function stops if the requested reference type is not configured
#' or if the file cannot be found.
#' @keywords internal
getReferenceFilePath <- function(config, ref_type) {
  
  if (!ref_type %in% names(config$reference_files)) {
    stop(paste("Unknown reference type:", ref_type))
  }
  
  reference_config <- config$reference_files[[ref_type]]
  if (!is.list(reference_config)) {
      stop(
          "Reference entry for '", ref_type,
          "' must include 'path' and 'column'.",
          call. = FALSE
      )
  }
  file_path <- reference_config$path

  if (is.null(file_path) || length(file_path) != 1 || is.na(file_path) || !nzchar(file_path)) {
      stop("Reference file path is missing for '", ref_type, "'.", call. = FALSE)
  }
  
  # Reference file paths are specified relative to project root
  # (can be anywhere: data/rds/grenoble/, data/intermediate/, etc.)
  if (!file.exists(file_path)) {
    stop(paste("Reference file not found:", file_path, 
               "\nMake sure the path in config$reference_files$", ref_type, " is correct"))
  }
  
  return(file_path)
}

#' Get the selected value column for a reference file
#'
#' Each reference entry must select a column with `column`.
#'
#' @keywords internal
getReferenceValueColumn <- function(config, ref_type) {
    reference_config <- config$reference_files[[ref_type]]
    if (!is.list(reference_config)) {
        stop(
            "Reference entry for '", ref_type,
            "' must include 'path' and 'column'.",
            call. = FALSE
        )
    }
    value_column <- reference_config$column

    if (!is.character(value_column) || length(value_column) != 1 || is.na(value_column) || !nzchar(value_column)) {
        stop("Reference 'column' must be one non-empty column name for '", ref_type, "'.", call. = FALSE)
    }

    value_column
}

#' Get an output file path
#'
#' Constructs the full path for an output file and creates its
#' destination directory if necessary.
#'
#' @param config A configuration list.
#' @param file_name Character string. Name of the output file.
#' @param output_type Character string specifying the output directory:
#'   `intermediate`, `output`, or `shape`. Defaults to `intermediate`.
#'
#' @return Character string containing the full output file path.
#'
#' @details
#' The destination directory is constructed using the configured
#' path and dataset area. Missing directories are created recursively.
#' @keywords internal
getOutputFilePath <- function(
    config,
    file_name,
    output_type = "intermediate"
) {

    if (!output_type %in% c("intermediate", "output")) {
        stop("Unknown output type: ", output_type)
    }

    base_path <- config$data_path

    dataset_id <- config$dataset$custom_id

    if (is.null(dataset_id) || !nzchar(dataset_id)) {
        dataset_id <- paste0(
            gsub("[^[:alnum:]]+", "_", config$dataset$name),
            "_",
            config$dataset$year
        )
    }

    dir_path <- file.path(base_path, output_type, dataset_id)

    if (!dir.exists(dir_path)) {
        dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
    }

    file.path(dir_path, file_name)
}

#' Get the path to a shapefile
#'
#' Checks and returns the path to a configured spatial partition shapefile.
#'
#' @param config A configuration list.
#' @param partition Character string. Configured spatial layer name, or a
#'   legacy shapefile path when using `shapefile_paths`.
#'
#' @return Character string containing the shapefile path.
#'
#' @details
#' Stops if the specified shapefile does not exist.
#' @keywords internal
getSpatialLayerConfig <- function(config, partition) {
    layer <- config$spatial_layers[[partition]]
    if (is.null(layer)) {
      stop("Spatial layer not found in configuration: ", partition)
    }

    if (!file.exists(layer$path)) {
      stop("Shapefile not found: ", layer$path)
    }

    return(list(
      partition = partition,
      path = layer$path,
      code_column = layer$code_column,
      name_column = layer$name_column
    ))
}

getSpatialPartitions <- function(config) {
  as.character(unlist(config$indicators_spatial_partitions, use.names = FALSE))
}

#' Get variable mappings from the configuration
#'
#' Retrieves variable mappings, optionally restricted to a specific
#' input table.
#'
#' @param config A configuration list containing a `variables_mapping`
#'   section.
#' @param table_name Optional character string identifying the table
#'   whose mappings should be retrieved, such as `trips`, `households`,
#'   `persons`, or `legs`. Defaults to `NULL`.
#'
#' @return A list of variable mappings for the requested table, or the
#'   complete mapping if `table_name` is `NULL`. Returns `NULL` if
#'   no variable mappings are configured.
#' @keywords internal
getVariableMapping <- function(
  config, 
  table_name = NULL
) {

  if (is.null(config$variables_mapping))
   return(NULL)

  if (!is.null(table_name) && !is.null(config$variables_mapping[[table_name]])) {
    return(config$variables_mapping[[table_name]])
  }
  
  return(config$variables_mapping)
}



