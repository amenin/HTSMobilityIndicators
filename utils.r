#!/usr/bin/env Rscript

source("config.r")

## -------------------------------------------------------------------------
# load packages

loadPackages <- function(packages){ # nolint
    for (p in packages){
        library(p, character.only=TRUE)
    }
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

    return(parser)
}