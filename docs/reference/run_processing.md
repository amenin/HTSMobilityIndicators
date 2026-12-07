# Run the HTS data preparation pipeline

Loads and validates the project configuration, then executes the
complete data preparation workflow:

1.  Processes territorial shapefiles and calculates spatial areas.

2.  Loads, cleans and serializes raw HTS datasets.

3.  Prepares derived datasets for indicator calculation.

## Usage

``` r
run_processing(config)
```

## Arguments

- config_path:

  Path to the YAML configuration file defining the dataset, input files,
  reference files and processing parameters.

## Value

Saves the processed spatial partitions and prepared HTS datasets as
intermediate RDS files.
