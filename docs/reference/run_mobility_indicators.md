# Calculate mobility indicators

Calculates mobility indicators for each configured spatial partition.
Loads the hourly origin-destination flow datasets, delegates the
calculations to
[`calculateMobilityIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateMobilityIndicators.md),
and combines the results across partitions.

## Usage

``` r
run_mobility_indicators(config)
```

## Arguments

- config:

  Configuration list containing the spatial partitions, indicator
  objects, and output paths.

## Value

No return value. Saves the combined mobility indicators as
`mobility_indicators.csv` in the configured output directory.

## See also

[`calculateMobilityIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateMobilityIndicators.md),
[`readIntermediateFiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/readIntermediateFiles.md)
