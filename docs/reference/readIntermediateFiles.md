# Read intermediate datasets for a spatial partition

Loads the intermediate datasets generated during data preparation for a
specified spatial partition.

## Usage

``` r
readIntermediateFiles(config, partition)
```

## Arguments

- config:

  Configuration list used to resolve intermediate file paths.

- partition:

  Character string identifying the spatial partition.

## Value

A named list of datasets:

- sectors_surface_df:

  Spatial sectors and their surface areas.

- population_df:

  Population data.

- hourly_activity_df:

  Hourly activity intervals.

- hourly_flows_df:

  Hourly origin-destination flows.

- hourly_trips_df:

  Hourly trip intervals.

## See also

[`getIntermediateFile()`](https://amenin.github.io/HTSMobilityIndicators/reference/getIntermediateFile.md)
