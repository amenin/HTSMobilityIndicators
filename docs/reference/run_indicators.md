# Run the mobility indicators pipeline

Executes the indicator calculation stages for the configured dataset:
presence indicators, flow indicators, mobility indicators, and sequence
classification.

## Usage

``` r
run_indicators(config)
```

## Arguments

- config:

  Configuration list defining the dataset, spatial partitions, input
  mappings, and indicator settings.

## Value

No return value. The function executes the indicator calculations and
saves their results to the configured output directory.

## See also

[`run_presence_indicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_presence_indicators.md),
[`run_flows_indicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_flows_indicators.md),
[`run_mobility_indicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_mobility_indicators.md),
[`run_sequences_classification()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_sequences_classification.md)
