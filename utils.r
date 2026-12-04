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
    parser$add_argument('-area', type='character', default = 'grenoble', help = "HTS' area name")
    parser$add_argument('-spss', type="character", default = 'data/SPSS/', help='path to the original HTS files')
    parser$add_argument('-csv', type = 'character', default = 'data/csv/', help = 'path to csv files')
    parser$add_argument('-shape', type = 'character', default = 'map/', help = 'path to the shape files')
    parser$add_argument('-rds', type = 'character', default = 'data/rds/', help = 'path to the previously treated data (saved as rds files)')
    parser$add_argument('-traminer', type = 'character', default = 'traminer/data/', help = 'path to files generated through traminer')

    return(parser)
}