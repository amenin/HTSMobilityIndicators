#!/usr/bin/env Rscript

# prepare_data_with_config.r
# Enhanced version of prepare_data.r that uses a configuration file
# This script processes raw HTS (Household Travel Survey) data and prepares it for indicator calculation
# It reads the survey data, transforms it, and saves intermediate processed datasets as RDS files
# 
# Usage: Rscript prepare_data_with_config.r -config path/to/config.yaml
#
# Output: Creates intermediate RDS files in data/intermediate/<area>/ directory:
#   - Processed data tables (trips, persons, households, legs)
#   - Reference tables (coem_ref, population)
#   - Spatial data (centroids, surface area, points per partition)
#   - Expanded tables for activity processing

source('utils.r')

loadPackages(c('lwgeom', 'sf', 'plyr', 'tidyverse', 'foreign', 'rlang', 'yaml'))

# Set default parser values through utils.r
# This creates the argument parser with standard options (config, area, paths, etc.)
parser <- setParser('Prepare files for indicators (config-based version)')

# Load necessary files for the data processing pipeline
source("file_io.r")

source("preprocessing/cleaning.R")
source("preprocessing/spatial_processing.R")
source("preprocessing/dataset_derivation.R")

run_processing <- function(config_path) {
	config <- setConfig(config_path) # Load and validate config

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