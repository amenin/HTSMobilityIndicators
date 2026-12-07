# Calculate presence indicators

Calculates presence indicators for each configured spatial partition.
Loads the required intermediate datasets, delegates the calculations to
[`calculatePresenceIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculatePresenceIndicators.md),
and combines the results across partitions.

## Usage

``` r
run_presence_indicators(config)
```

## Arguments

- config:

  Configuration list containing the spatial partitions and output paths.

## Value

No return value. Saves the combined results as `presence_indicators.csv`
in the configured output directory.

## See also

[`calculatePresenceIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculatePresenceIndicators.md),
[`readIntermediateFiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/readIntermediateFiles.md)
