# Process all configured spatial partitions

Iterates over the shapefile paths defined in the configuration and
processes each spatial partition individually.

## Usage

``` r
processSpatialPartitions(config)
```

## Arguments

- config:

  Configuration containing shapefile paths and output paths.

## Value

Processes and saves the spatial properties of all configured partitions
as intermediate RDS files.
