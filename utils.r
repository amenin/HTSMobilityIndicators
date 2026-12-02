#!/usr/bin/env Rscript

source("config.r")

## -------------------------------------------------------------------------
# load packages

loadPackages <- function(packages){ # nolint
    for (p in packages){
        library(p, character.only=TRUE)
    }
}

getArgs <- function(){
    parser$parse_args()
}

setConfig <- function(config) {
  # Load and validate configuration from YAML file
  # This reads the config file specified via -config argument
  # and validates that all required fields are present
  config <- loadConfig(config)
  validateConfig(config)
  return(config)
}

setParser <- function(title){
    loadPackages(c('argparse'))    

    parser <- ArgumentParser(description = title)
    
    parser$add_argument('-config', type="character", required = TRUE, help='Path to YAML configuration file')
    parser$add_argument('-area', type='character', default = 'grenoble', help = "HTS' area name")
    parser$add_argument('-spss', type="character", default = 'data/SPSS/', help='path to the original HTS files')
    parser$add_argument('-csv', type = 'character', default = 'data/csv/', help = 'path to csv files')
    parser$add_argument('-shape', type = 'character', default = 'map/', help = 'path to the shape files')
    parser$add_argument('-rds', type = 'character', default = 'data/rds/', help = 'path to the previously treated data (saved as rds files)')
    parser$add_argument('-traminer', type = 'character', default = 'traminer/data/', help = 'path to files generated through traminer')

    return(parser)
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


loadRDSFile <- function(file_path){
  print(paste('Loading data from', file_path))
  readRDS(file_path)
}

factorToNumeric <- function(x) (as.numeric(as.character(x)))


getFilePath <- function(file_path, file_name){
  paste0(file_path, args$area, '/', file_name)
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