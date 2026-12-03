#!/usr/bin/env Rscript

## -------------------------------------------------------------------------
# Configuration management for HTS datasets

loadConfig <- function(config_path) {
  # Load a YAML configuration file and return as a list
  #
  # Args:
  #   config_path: Path to the YAML config file
  #
  # Returns:
  #   List containing the configuration
  
  loadPackages(c('yaml'))
  
  if (!file.exists(config_path)) {
    stop(paste("Configuration file not found:", config_path))
  }
  
  config <- yaml::read_yaml(config_path)
  print(paste("Configuration loaded from:", config_path))
  print(paste("Dataset:", config$dataset$name))
  
  return(config)
}

validateConfig <- function(config) {
  # Validate that the configuration has all required fields and paths exist
  #
  # Args:
  #   config: Configuration list from loadConfig()
  #
  # Returns:
  #   TRUE if valid, stops with error message if not
  
  # Check required top-level keys
  required_keys <- c('dataset', 'paths', 'input_files', 'reference_files', 'spatial_partitions', 'shapefile_paths')
  missing_keys <- setdiff(required_keys, names(config))
  if (length(missing_keys) > 0) {
    stop(paste("Missing configuration sections:", paste(missing_keys, collapse=", ")))
  }
  
  # Check required dataset keys
  if (!all(c('name', 'area') %in% names(config$dataset))) {
    stop("Configuration must include dataset.name and dataset.area")
  }
  
  # Check required paths: input, intermediate, output, shape, traminer
  required_paths <- c('input', 'intermediate', 'output', 'shape', 'traminer')
  missing_paths <- setdiff(required_paths, names(config$paths))
  if (length(missing_paths) > 0) {
    stop(paste("Missing path configurations:", paste(missing_paths, collapse=", ")))
  }
  
  # Check required input files (English names)
  required_files <- c('trips', 'households', 'persons', 'legs')
  missing_files <- setdiff(required_files, names(config$input_files))
  if (length(missing_files) > 0) {
    stop(paste("Missing input file configurations:", paste(missing_files, collapse=", ")))
  }
  
  # Check required reference files (variables_mapping is now in YAML config section)
  required_refs <- c('socio_demographics', 'activities', 'modes', "space")
  missing_refs <- setdiff(required_refs, names(config$reference_files))
  if (length(missing_refs) > 0) {
    stop(paste("Missing reference file configurations:", paste(missing_refs, collapse=", ")))
  }
  
  # Check required variables_mapping section
  if (!('variables_mapping' %in% names(config))) {
    stop("Missing variables_mapping configuration section")
  }
  
  print("Configuration validation passed")
  return(TRUE)
}

getInputFilePath <- function(config, file_type) {
  # Get the full path to an input HTS file (deprecated for trips - use getInputFilePaths)
  #
  # Args:
  #   config: Configuration list
  #   file_type: Type of file - one of 'trips', 'households', 'persons', 'legs'
  #
  # Returns:
  #   Full path to the file
  
  if (!file_type %in% names(config$input_files)) {
    stop(paste("Unknown file type:", file_type))
  }
  
  file_name <- config$input_files[[file_type]]
  base_path <- config$paths$spss
  
  # Handle both relative and absolute paths
  if (substr(base_path, 1, 1) == "/") {
    full_path <- paste0(base_path, file_name)
  } else {
    full_path <- paste0(base_path, config$dataset$area, "/", file_name)
  }
  
  if (!file.exists(full_path)) {
    stop(paste("Input file not found:", full_path))
  }
  
  return(full_path)
}

getReferenceFilePath <- function(config, ref_type) {
  # Get the full path to a reference file
  #
  # Args:
  #   config: Configuration list
  #   ref_type: Type of reference - one of 'space', 'semantic', 'activities', 'modes'
  #
  # Returns:
  #   Full path to the file
  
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

getOutputFilePath <- function(config, file_name, output_type = 'intermediate') {
  # Get the full output path for a file
  #
  # Args:
  #   config: Configuration list
  #   file_name: Name of the output file
  #   output_type: Type of output - 'intermediate' (RDS), 'output' (CSV/JSON), or 'shape'
  #
  # Returns:
  #   Full path to the output file
  if (!output_type %in% c('intermediate', 'output', 'shape')) {
    stop(paste("Unknown output type:", output_type))
  }
  
  base_path <- config$paths[[output_type]]
  
  # Ensure output directory exists
  dir_path <- paste0(base_path, config$dataset$area)
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
  }
  
  return(paste0(dir_path, "/", file_name))
}

getShapeFilePath <- function(config, partition_path) {
  # Get the full path to a shapefile for a partition
  #
  # Args:
  #   config: Configuration list
  #   partition_path: Full path to the shapefile (relative to project root)
  #
  # Returns:
  #   Full path to the shapefile
  
  # Paths are specified relative to project root in the config
  full_path <- partition_path
  
  if (!file.exists(full_path)) {
    stop(paste("Shapefile not found:", full_path))
  }
  
  return(full_path)
}

getVariableMapping <- function(config, table_name) {
  # Get the variable mapping for a specific table
  #
  # Args:
  #   config: Configuration list
  #   table_name: Name of table - 'trips', 'households', 'persons', or 'legs'
  #
  # Returns:
  #   List of variable mappings for that table
  if (!is.null(config$variables_mapping) && !is.null(config$variables_mapping[[table_name]])) {
    return(config$variables_mapping[[table_name]])
  }
  
  # Fallback: load from variables_ref file (legacy behavior)
  vars_path <- getReferenceFilePath(config, 'variables')
  vars <- readRDS(vars_path)
  vars <- vars %>% spread(ref, variable)
  vars <- vars %>% replace(is.na(.), '*')
  
  return(vars)
}

getInputFilePaths <- function(config, file_type) {
  # Get file paths for any input data type, handling both single and multiple files
  #
  # Args:
  #   config: Configuration list
  #   file_type: Type of file - 'trips', 'households', 'persons', or 'legs'
  #
  # Returns:
  #   Character vector of file paths (one or more)
  
  if (!('input_files' %in% names(config))) {
    stop("Configuration must include input_files section")
  }
  
  if (!(file_type %in% names(config$input_files))) {
    stop(paste("Configuration must include input_files.", file_type, sep=""))
  }
  
  file_config <- config$input_files[[file_type]]
  base_path <- config$paths$input
  
  # Determine if it's a single file or list
  if (is.list(file_config)) {
    # Multiple files to merge
    file_names <- unlist(file_config)
  } else {
    # Single file
    file_names <- file_config
  }
  
  # Build full paths (paths are relative to project root)
  full_paths <- sapply(file_names, function(file_name) {
    # Check if it's already a full path (contains directory separator or starts with known base dirs)
    # e.g., "data/SPSS/grenoble/file.sav" or "/absolute/path/to/file.sav"
    has_path_separator <- grepl("/", file_name)
    starts_with_root <- grepl("^/", file_name)
    starts_with_data <- grepl("^data/", file_name)
    
    if (starts_with_root || starts_with_data || has_path_separator) {
      # Already a full path relative to project root
      full_path <- file_name
    } else {
      # Simple filename - prepend base_path
      full_path <- paste0(base_path, file_name)
    }
    
    if (!file.exists(full_path)) {
      stop(paste(toupper(file_type), "file not found:", full_path))
    }
    
    return(full_path)
  }, USE.NAMES = FALSE)
  
  return(full_paths)
}

getDeplacementFilePaths <- function(config) {
  # Legacy wrapper - calls getInputFilePaths for backward compatibility (deprecated)
  # Use getInputFilePaths(config, 'trips') instead
  getInputFilePaths(config, 'trips')
}

mergeHtsFiles <- function(file_paths, file_type, vars, config = NULL) {
  # Load and merge multiple HTS SPSS files of the same type
  #
  # Args:
  #   file_paths: Character vector of SPSS file paths
  #   file_type: Type of file - 'trips', 'households', 'persons', or 'legs'
  #   vars: Variable mapping from loadVariableMapping()
  #   config: Configuration list (optional, used for error reporting)
  #
  # Returns:
  #   Merged data frame with all standardized columns
  #
  # Throws:
  #   Informative error messages if merge fails
  
  if (length(file_paths) == 0) {
    stop(paste("No", file_type, "file paths provided"))
  }
  
  if (length(file_paths) == 1) {
    # Single file - no merge needed
    print(paste("Loading single", file_type, "file:", file_paths[1]))
    return(loadHtsFile(file_paths[1], file_type, vars))
  }
  
  # Multiple files - load and merge
  print(paste("Loading and merging", length(file_paths), file_type, "files:"))
  
  dfs <- list()
  for (i in seq_along(file_paths)) {
    print(paste("  [", i, "/", length(file_paths), "] ", file_paths[i], sep = ""))
    tryCatch({
      dfs[[i]] <- loadHtsFile(file_paths[i], file_type, vars)
    }, error = function(e) {
      msg <- paste(
        "ERROR: Failed to load", file_type, "file at index", i, ":",
        file_paths[i], "\n",
        "Reason:", conditionMessage(e), "\n",
        "Common issues:\n",
        "  - File is corrupted or not a valid SPSS file (.sav)\n",
        "  - File has incompatible structure (column names or types)\n",
        "  - Variables reference file lists columns not present in this file\n",
        "  - File may be using a different SPSS format version"
      )
      stop(msg)
    })
  }
  
  print(paste("Attempting to merge", file_type, "files..."))
  
  tryCatch({
    # Bind rows from all files
    merged_df <- bind_rows(dfs)
    print(paste("✓ Successfully merged", length(dfs), file_type, "files"))
    print(paste("  Total rows:", nrow(merged_df)))
    return(merged_df)
  }, error = function(e) {
    # Provide detailed error message
    print(paste("\nERROR: Merge of", file_type, "files failed!"))
    print("Possible causes and solutions:")
    print("")
    print("1. INCOMPATIBLE COLUMN NAMES:")
    print("   - Each file must have the same column names after SPSS load")
    print("   - Check that all files use the same column names")
    print("   - Variable mapping in config must match all files")
    print("")
    print("2. INCOMPATIBLE DATA TYPES:")
    print("   - Each file must have columns with compatible types")
    print("   - E.g., if one file has numeric and another has character, merge fails")
    print("   - Solution: Ensure files have identical structure")
    print("")
    print("3. MISSING COLUMNS:")
    print("   - Some files may have extra or missing columns")
    print("   - Solution: Verify all files have been created from same survey version")
    print("")
    print("Technical error details:")
    print(conditionMessage(e))
    
    stop("Cannot proceed with conflicting file structures. Please verify data files.")
  })
}

mergeDeplacementFiles <- function(file_paths, vars, config = NULL) {
  # Legacy wrapper - calls mergeHtsFiles for trips (deprecated)
  # Use mergeHtsFiles(file_paths, 'trips', vars, config) instead
  mergeHtsFiles(file_paths, 'trips', vars, config)
}

loadHtsFile <- function(file_path, file_type, vars) {
  # Load a single HTS SPSS file and standardize columns based on file type
  #
  # Args:
  #   file_path: Path to the SPSS file
  #   file_type: Type of file - 'trips', 'households', 'persons', or 'legs'
  #   vars: Variable mapping
  #
  # Returns:
  #   Data frame with standardized column names
  
  getTIRA <- function(x) (as.numeric(substr(x, 1, 3)))
  getP2 <- function(x) (substr(x, 4, 6))
  
  # Load raw SPSS file
  df <- read.spss(file_path, to.data.frame = TRUE) %>%
    mutate_all(factorToNumeric)
  
  # Apply type-specific transformations
  if (file_type == 'trips') {
    df <- df %>%
      rename(TIRA = vars$pulling, ECH = vars$sample, P0 = vars$person, D1 = vars$disp_nb,
             D2 = vars$depart_motif,
             D3 = vars$origin,
             D7 = vars$destination,
             D5 = vars$arrival_motif) %>%
      mutate_at(if(vars$depart_min == '*') vars$depart_hour else integer(0), 
                function(x) (str_pad(x, 4, pad = 0))) %>%
      mutate_at(if(vars$arrival_min == '*') vars$arrival_hour else integer(0), 
                function(x) (str_pad(x, 4, pad = 0))) %>%
      mutate(D4A = as.numeric(if(vars$depart_min == '*') substr(!!!syms(vars$depart_hour), 1, 2) 
                              else !!!syms(vars$depart_hour))) %>%
      mutate(D4B = as.numeric(if(vars$depart_min == '*') substr(!!!syms(vars$depart_hour), 3, 4) 
                              else !!!syms(vars$depart_min))) %>%
      mutate(D8A = as.numeric(if(vars$arrival_min == '*') substr(!!!syms(vars$arrival_hour), 1, 2) 
                              else !!!syms(vars$arrival_hour))) %>%
      mutate(D8B = as.numeric(if(vars$arrival_min == '*') substr(!!!syms(vars$arrival_hour), 3, 4) 
                              else !!!syms(vars$arrival_min))) %>%
      mutate(DP2 = if(vars$trips_id == '*') getP2(TIRA) else !!!syms(vars$trips_id)) %>%
      mutate(TIRA = if(vars$trips_id == '*') getTIRA(TIRA) else !!!syms(vars$pulling))
      
  } else if (file_type == 'households') {
    df <- df %>%
      rename(TIRA = vars$pulling, ECH = vars$sample, coem = vars$coem) %>%
      mutate(MP3 = if(vars$households_id == '*') getP2(TIRA) else !!!syms(vars$households_id)) %>%
      mutate(TIRA = if(vars$households_id == '*') getTIRA(TIRA) else !!!syms(vars$pulling))
      
  } else if (file_type == 'persons') {
    df <- df %>%
      rename(TIRA = vars$pulling, ECH = vars$sample, P0 = vars$person, P25 = vars$moving) %>%
      mutate(PP2 = if(vars$persons_id == '*') getP2(TIRA) else !!!syms(vars$persons_id)) %>%
      mutate(TIRA = if(vars$persons_id == '*') getTIRA(TIRA) else !!!syms(vars$pulling))
      
  } else if (file_type == 'legs') {
    df <- df %>%
      rename(TIRA = vars$pulling, ECH = vars$sample, P0 = vars$person, D1 = vars$disp_nb, 
             T1 = vars$trip_nb, T3 = vars$mode) %>%
      mutate(DP2 = if(vars$trips_id == '*') getP2(TIRA) else !!!syms(vars$trips_id)) %>%
      mutate(TIRA = if(vars$trips_id == '*') getTIRA(TIRA) else !!!syms(vars$pulling))
  } else {
    stop(paste("Unknown file type:", file_type))
  }
  
  return(df)
}

