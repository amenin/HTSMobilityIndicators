# Read and prepare reference datasets

Loads the spatial, activity, and transport mode reference datasets
specified in the configuration. Converts their code and identifier
columns to numeric values.

## Usage

``` r
readReferenceFiles(config)
```

## Arguments

- config:

  Configuration list containing the reference file paths.

## Value

A named list containing three reference datasets:

- space:

  Spatial reference data, with all columns converted to numeric.

- activities:

  Activity reference data, with the `code` column converted to numeric.

- transport_modes:

  Transport mode reference data, with the `code` column converted to
  numeric.

## See also

[`loadReferenceFile()`](https://amenin.github.io/HTSMobilityIndicators/reference/loadReferenceFile.md)
