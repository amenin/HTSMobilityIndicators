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
loadHTSFiles <- function(config) {

    input_files <- config$input_files
	print(input_files)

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

#' Read and merge HTS SPSS files
#'
#' Reads one or more SPSS files and combines their observations into
#' a single data frame when multiple files are provided.
#'
#' @param file_paths Character vector containing the paths to SPSS
#'   (`.sav`) files.
#'
#' @return A data frame containing the observations from all input files.
#'   If only one file is provided, returns its contents without merging.
#'
#' @details
#' Each file is read using [foreign::read.spss()] with
#' `to.data.frame = TRUE`.
#' Multiple data frames are combined row-wise using [dplyr::bind_rows()].
#' Columns missing from individual files are filled with `NA`.
#'
#' @throws Stops if no paths are provided, a file does not exist,
#'   an SPSS file cannot be read, or the data frames cannot be merged.
#'
#' @seealso [loadHTSFiles()]
mergeHtsFiles <- function(file_paths) {

    if (is.null(file_paths) || length(file_paths) == 0) {
        stop("No file paths provided.")
    }

    dfs <- lapply(file_paths, function(file_path) {

        if (!file.exists(file_path)) {
            stop("File not found: ", file_path)
        }

        message("Loading: ", file_path)

        tryCatch(
            foreign::read.spss(
                file_path,
                to.data.frame = TRUE
            ),
            error = function(e) {
                stop(
                    "Failed to load file: ", file_path,
                    "\nReason: ", conditionMessage(e),
                    call. = FALSE
                )
            }
        )
    })

    if (length(dfs) == 1) {
        return(dfs[[1]])
    }

    tryCatch(
        dplyr::bind_rows(dfs),
        error = function(e) {
            stop(
                "Failed to merge files: ",
                paste(file_paths, collapse = ", "),
                "\nReason: ", conditionMessage(e),
                call. = FALSE
            )
        }
    )
}

# Save dataset as rds or csv as intermediate files
saveIntermediateFile <- function(
    data, 
    config, 
    filename, 
    csv = FALSE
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

readFile <- function(file_path) {
    if (grepl("\\.csv$", file_path, ignore.case = TRUE)) {
        readr::read_csv(file_path, show_col_types = FALSE)
    } else {
        readRDS(file_path)
    }
}

getIntermediateFile <- function(config, filename) {
  file_path <- getOutputFilePath(config, filename, "intermediate") # Default type: intermediate

  if (!file.exists(file_path)) {
    message("File not found: ", file_path)
    return(NULL)
  }

  readFile(file_path)
}

loadReferenceFile <- function(config, ref_type) {
  file_path <- getReferenceFilePath(config, ref_type)
  print(paste('Loading reference file:', ref_type, 'from', file_path))
  readFile(file_path)
}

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