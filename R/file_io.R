#' Load all configured HTS input files
#'
#' Reads all input files specified in the dataset configuration.
#' Files belonging to the same input type are merged into a single
#' data frame.
#'
#' @param config A configuration list containing an `input_files` section.
#'   Each entry must be named after its input type and contain one or
#'   more file paths.
#'
#' @return A named list of data frames. Each element corresponds to an
#'   input file type, such as `trips`, `households`, `persons`, or `legs`.
#'
#' @details
#' Iterates over the configured input file types and delegates file
#' reading and merging to [mergeHtsFiles()].
#'
#' @seealso [mergeHtsFiles()]
#' @keywords internal
loadHTSFiles <- function(config) {

    input_files <- config$input_files

    if (is.null(input_files) || length(input_files) == 0) {
        stop("No input files provided.")
    }

    file_types <- names(input_files)

    if (is.null(file_types) || any(file_types == "")) {
        stop("All input files must have a file type as their name.")
    }

    hts_files <- lapply(file_types, function(file_type) {

        file_paths <- input_files[[file_type]]

        mergeHtsFiles(file_paths)
    })

    names(hts_files) <- file_types

    return(hts_files)
}

#' Read and merge HTS input files
#'
#' Reads one or more input files and combines their observations
#' row-wise when multiple files are provided.
#'
#' @param file_paths Character vector containing input file paths.
#'
#' @return A data frame containing the observations from all files.
#'
#' @seealso [readFile()]
#' @keywords internal
mergeHtsFiles <- function(file_paths) {

    if (is.null(file_paths) || length(file_paths) == 0) {
        stop("No file paths provided.", call. = FALSE)
    }

    dfs <- lapply(file_paths, readFile)

    if (length(dfs) == 1) {
        return(dfs[[1]])
    }

    validateFileSchemas(dfs, file_paths)

    dplyr::bind_rows(dfs)
}

# TODO: test with Lyon datasets
#' Validate schemas before merging datasets
#'
#' Checks column names and data types across datasets.
#' Missing or additional columns generate warnings, while incompatible
#' data types raise an error.
#'
#' @param dfs List of data frames to compare.
#' @param file_paths Character vector containing the corresponding file paths.
#'
#' @return Invisibly returns TRUE if schemas are compatible.
#'
#' @keywords internal
validateFileSchemas <- function(dfs, file_paths) {

    reference_names <- names(dfs[[1]])
    reference_file <- file_paths[[1]]

    errors <- character()
    warnings <- character()

    for (i in seq_along(dfs)[-1]) {

        current_names <- names(dfs[[i]])

        missing <- setdiff(reference_names, current_names)
        additional <- setdiff(current_names, reference_names)

        if (length(missing) > 0) {
            warnings <- c(
                warnings,
                paste0(
                    file_paths[[i]],
                    ": missing columns: ",
                    paste(missing, collapse = ", ")
                )
            )
        }

        if (length(additional) > 0) {
            warnings <- c(
                warnings,
                paste0(
                    file_paths[[i]],
                    ": additional columns: ",
                    paste(additional, collapse = ", ")
                )
            )
        }

        # Check types of columns present in both datasets
        common_names <- intersect(reference_names, current_names)

        for (column in common_names) {

            compatible <- tryCatch(
                {
                    vctrs::vec_ptype2(
                        dfs[[1]][[column]],
                        dfs[[i]][[column]]
                    )
                    TRUE
                },
                error = function(e) FALSE
            )

            if (!compatible) {
                errors <- c(
                    errors,
                    paste0(
                        file_paths[[i]],
                        ": incompatible type for column '", column,
                        "' (", paste(class(dfs[[i]][[column]]), collapse = "/"),
                        "; reference type: ",
                        paste(class(dfs[[1]][[column]]), collapse = "/"),
                        " in ", reference_file, ")"
                    )
                )
            }
        }
    }

    if (length(warnings) > 0) {
        warning(
            "Schema differences detected:\n- ",
            paste(warnings, collapse = "\n- "),
            call. = FALSE
        )
    }

    if (length(errors) > 0) {
        stop(
            "Input files have incompatible schemas:\n- ",
            paste(errors, collapse = "\n- "),
            call. = FALSE
        )
    }

    invisible(TRUE)
}

#' Save an intermediate dataset
#'
#' Saves a dataset as an RDS file in the configured intermediate output
#' directory. Optionally, also exports the dataset as a CSV file.
#'
#' @param data Data frame or R object to save.
#' @param config Configuration list used to resolve the output directory.
#' @param filename Base filename, without the file extension.
#' @param csv Logical. If `TRUE`, also saves the dataset as a CSV file.
#'   Defaults to `FALSE`.
#'
#' @return No return value. The function saves the dataset to disk.
#'
#' @keywords internal
saveIntermediateFile <- function(
    data, 
    config, 
    filename, 
    csv = TRUE #TODO: change this before publishing
) {
    message("Saving ", filename, " data...")

    saveRDS(
        data,
        getOutputFilePath(config, paste0(filename, ".rds"), "intermediate")
    )

    if (csv) {
        readr::write_csv(
            data,
            getOutputFilePath(config, paste0(filename, ".csv"), "intermediate")
        )
    }
}

saveAsGeoJSON <- function(data, config, filename) {
    if (is.na(sf::st_crs(data))) {
        warning(
            "Cannot write GeoJSON: spatial data has no coordinate reference system. Skipping GeoJSON export.",
            call. = FALSE
        )
        return(invisible(NULL))
    }

    geojson_data <- sf::st_transform(data, "OGC:CRS84")

    sf::st_write(
        geojson_data,
        getOutputFilePath(config, paste0(filename, ".geojson"), "output"),
        driver = "GeoJSON",
        layer_options = "RFC7946=YES",
        delete_dsn = TRUE
    )
}

#' Read a dataset from a file
#'
#' Detects the file format from its extension and reads its contents.
#'
#' @param file_path Path to the file.
#'
#' @return The contents of the file.
#'
#' @keywords internal
readFile <- function(file_path) {

    if (!file.exists(file_path)) {
        stop("File not found: ", file_path, call. = FALSE)
    }

    extension <- tolower(tools::file_ext(file_path))

    message("Loading: ", file_path)

    tryCatch(
        switch(
            extension,
            sav = foreign::read.spss(file_path, to.data.frame = TRUE),
            csv = readr::read_delim(
                file_path,
                delim = detectCsvDelimiter(file_path),
                show_col_types = FALSE
            ),
            xls = readxl::read_excel(file_path),
            xlsx = readxl::read_excel(file_path),
            rds = readRDS(file_path),
            stop("Unsupported file format: .", extension, call. = FALSE)
        ),
        error = function(e) {
            stop(
                "Failed to read file: ", file_path,
                "\nReason: ", conditionMessage(e),
                call. = FALSE
            )
        }
    )
}

detectCsvDelimiter <- function(file_path) {

    first_lines <- readLines(file_path, n = 5, warn = FALSE)

    delimiters <- c("," = ",", ";" = ";", "\t" = "\t")

    counts <- vapply(
        delimiters,
        function(delimiter) {
            max(stringr::str_count(first_lines, stringr::fixed(delimiter)))
        },
        numeric(1)
    )

    delimiter <- names(which.max(counts))

    if (max(counts) == 0) {
        stop("Could not detect CSV delimiter: ", file_path)
    }

    delimiters[[delimiter]]
}

#' Load an intermediate dataset
#'
#' Resolves the path of a file in the configured intermediate output
#' directory and reads it if it exists.
#'
#' @param config Configuration list used to resolve the intermediate
#'   output directory.
#' @param filename Name of the intermediate file, including its extension.
#'
#' @return The contents of the file, or `NULL` if the file does not exist.
#'
#' @seealso [saveIntermediateFile()]
#'
#' @keywords internal
getIntermediateFile <- function(config, filename) {
  file_path <- getOutputFilePath(config, filename, "intermediate") # Default type: intermediate

  if (!file.exists(file_path)) {
    message("File not found: ", file_path)
    return(NULL)
  }

  readFile(file_path)
}

#' Load a reference dataset
#'
#' Resolves the path of a reference file from the configuration and
#' reads its contents.
#'
#' @param config Configuration list containing the reference file paths.
#' @param ref_type Name identifying the reference file to load.
#'
#' @return The contents of the reference file, read as a data frame
#'   for CSV files or as an R object for RDS files.
#'
#' @seealso [readFile()]
#'
#' @keywords internal
loadReferenceFile <- function(config, ref_type) {
  file_path <- getReferenceFilePath(config, ref_type)
  print(paste('Loading reference file:', ref_type, 'from', file_path))
  readFile(file_path)
}


#' Load the generated spatial-reference intermediate
#'
#' Generates and saves the reference from configured shapefiles when the
#' intermediate does not exist yet.
#'
#' @param config Dataset configuration.
#' @return The spatial-reference data frame.
#' @keywords internal
getSpatialReference <- function(config) {
    space_ref <- getIntermediateFile(config, "space_ref.rds")
    if (is.null(space_ref)) {
        space_ref <- deriveSpaceReference(config, save_intermediate = TRUE)
    }
    space_ref
}

#' Export flow indicators as JSON
#'
#' Converts the matrix column of a flow indicators dataset into a
#' JSON-compatible representation and saves the result in the
#' configured output directory.
#'
#' Each matrix is represented by its row names (`sectors`) and its
#' row values (`values`).
#'
#' @param flows_df Data frame containing flow indicators. It must include
#'   a `matrix` column containing matrices with row names identifying
#'   the sectors.
#' @param config Configuration list used to resolve the output directory.
#'
#' @return No return value. The JSON file is written to the configured
#'   output directory as `flows_indicators.json`.
#'
#' @seealso [jsonlite::write_json()]
#'
#' @keywords internal
saveFlowsAsJson <- function(flows_df, config) {

    flows_json <- flows_df %>%
        mutate(
            matrix = purrr::map(matrix, function(mat) {
                list(
                    sectors = rownames(mat),
                    values = unname(asplit(mat, 1))
                )
            })
        )

    output_file <- getOutputFilePath(
        config,
        "flows_indicators.json",
        "output"
    )

    jsonlite::write_json(
        flows_json,
        path = output_file,
        dataframe = "rows",
        auto_unbox = TRUE,
        na = "null",
        pretty = TRUE
    )

    message("Flow indicators saved to ", output_file)
}
