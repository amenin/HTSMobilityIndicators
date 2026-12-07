# Process a spatial partition shapefile

Loads a shapefile, repairs invalid geometries, calculates polygon
surface areas and saves the results as an intermediate RDS file.

## Usage

``` r
processSpatialPartition(config, partition_path)
```

## Arguments

- config:

  Configuration containing shapefile and output paths.

- partition_path:

  Path identifying the shapefile to process, relative to the configured
  shape directory.

## Value

Saves an intermediate RDS file containing polygon identifiers and
surface areas.
