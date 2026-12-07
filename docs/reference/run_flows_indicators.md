# Calculate flow indicators

Calculates flow indicators for each configured spatial partition. Loads
the hourly origin-destination flow datasets, delegates the calculations
to
[`calculateFlowIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateFlowIndicators.md),
and combines the results across partitions.

## Usage

``` r
run_flows_indicators(config)
```

## Arguments

- config:

  Configuration list containing the spatial partitions and output paths.

## Value

No return value. Saves the combined flow indicators as
`flows_indicators.json` in the configured output directory.

## See also

[`calculateFlowIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateFlowIndicators.md),
[`readIntermediateFiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/readIntermediateFiles.md),
[`saveFlowsAsJson()`](https://amenin.github.io/HTSMobilityIndicators/reference/saveFlowsAsJson.md)
