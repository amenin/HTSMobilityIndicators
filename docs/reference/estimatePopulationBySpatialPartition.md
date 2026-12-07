# Estimate population by spatial partition

Estimates the survey-represented population for each spatial sector,
using household expansion weights. Population estimates are separated
into movers and stationary persons.

## Usage

``` r
estimatePopulationBySpatialPartition(config)
```

## Arguments

- config:

  Project configuration loaded from a YAML file.

## Value

Saves one population dataset per configured spatial partition in the
intermediate data directory.
