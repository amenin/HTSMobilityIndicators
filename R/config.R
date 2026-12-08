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
#'   `activities`, `modes`, `space`).
#'   \item Variable mappings.
#' }
#'
#' @seealso [loadConfig()]
#' @export
validateConfig <- function(config) {
  
  # Check required top-level keys
  required_keys <- c('dataset', 'data_path', 'input_files', 'reference_files', 'spatial_partitions', 'shapefile_paths')
  missing_keys <- setdiff(required_keys, names(config))
  if (length(missing_keys) > 0) {
    stop(paste("Missing configuration sections:", paste(missing_keys, collapse=", ")))
  }
  
  # Check required dataset keys
  if (!all(c('name', 'area') %in% names(config$dataset))) {
    stop("Configuration must include dataset.name and dataset.area")
  }
  
  # Check required input files (English names)
  required_files <- c('trips', 'households', 'persons', 'legs')
  missing_files <- setdiff(required_files, names(config$input_files))
  if (length(missing_files) > 0) {
    stop(paste("Missing input file configurations:", paste(missing_files, collapse=", ")))
  }
  
  # Check required reference files (variables_mapping is now in YAML config section)
  required_refs <- c('socio_demographics', 'activities', 'transport_modes', "space")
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

    for (ref_type in names(config$reference_files)) {

        file_path <- getReferenceFilePath(config, ref_type)

        expected_columns <- getExpectedReferenceColumns(
            ref_type,
            config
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

getExpectedReferenceColumns <- function(ref_type, config = NULL) {

    mapping_columns <- c("code", "value")

    switch(
        ref_type,
        socio_demographics = c(
            "variable",
            "original_value",
            "mapped_value"
        ),
        activities = mapping_columns,
        transport_modes = mapping_columns,
        space = config$spatial_partitions,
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
  
  file_path <- config$reference_files[[ref_type]]
  
  # Reference file paths are specified relative to project root
  # (can be anywhere: data/rds/grenoble/, data/intermediate/, etc.)
  if (!file.exists(file_path)) {
    stop(paste("Reference file not found:", file_path, 
               "\nMake sure the path in config$reference_files$", ref_type, " is correct"))
  }
  
  return(file_path)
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

    if (is.null(base_path) || !nzchar(base_path)) {
        stop("Missing data_path in configuration.")
    }

    dir_path <- file.path(
        base_path,
        output_type,
        config$dataset$area
    )

    if (!dir.exists(dir_path)) {
        dir.create(
            dir_path,
            recursive = TRUE,
            showWarnings = FALSE
        )
    }

    file.path(dir_path, file_name)
}

#' Get the path to a shapefile
#'
#' Checks and returns the path to a configured spatial partition shapefile.
#'
#' @param config A configuration list.
#' @param partition_path Character string. Path to the shapefile,
#'   relative to the project root.
#'
#' @return Character string containing the shapefile path.
#'
#' @details
#' Stops if the specified shapefile does not exist.
#' @keywords internal
getShapeFilePath <- function(config, partition_path) {

  full_path <- partition_path
  
  if (!file.exists(full_path)) {
    stop(paste("Shapefile not found:", full_path))
  }
  
  return(full_path)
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



