#!/usr/bin/env Rscript

loadPackages(c('lwgeom', 'sf', 'plyr', 'tidyverse', 'foreign', 'rlang', 'yaml'))

source("data_processing/cleaning.R")
source("data_processing/spatial_processing.R")
source("data_processing/dataset_derivation.R")


#' Run the HTS data preparation pipeline
#'
#' Loads and validates the project configuration, then executes the
#' complete data preparation workflow:
#' \enumerate{
#'   \item Processes territorial shapefiles and calculates spatial areas.
#'   \item Loads, cleans and serializes raw HTS datasets.
#'   \item Prepares derived datasets for indicator calculation.
#' }
#'
#' @param config_path Path to the YAML configuration file defining the
#'   dataset, input files, reference files and processing parameters.
#'
#' @return Saves the processed spatial partitions and prepared HTS datasets
#'   as intermediate RDS files.
run_processing <- function(config) {
	# config <- setConfig(config_path) # Load and validate config

	message(paste("Processing territorial partitions:", length(config$partitions), "files"))
	processSpatialPartitions(config)

	message("Cleaning input HTS files and creating intermediate RDS serializations.")
	cleanHTSFiles(config)

	message("Preparing derived datasets for indicator calculation.")
	prepareDerivedDatasets(config)

	print(paste0(paste(rep("-", 50), collapse="")))
	print(paste("Data preparation complete for:", config$dataset$name))
	print(paste0(paste(rep("-", 50), collapse="")))
}

# Main execution
main <- function() {
  args <- parser$parse_args()
  run_processing(args$config)
}

# Run only when explicitly executed as a script
if (sys.nframe() == 0) {
  main()
}