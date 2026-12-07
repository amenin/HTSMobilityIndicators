# Run the HTS mobility indicators pipeline

Loads and validates the dataset configuration, then executes the data
processing and indicator calculation stages.

## Usage

``` r
run_pipeline(config_path)
```

## Arguments

- config_path:

  Path to the YAML configuration file.

## Value

No return value. Executes the pipeline and saves the generated datasets
and indicators to the configured output directories.

## See also

[`loadConfig()`](https://amenin.github.io/HTSMobilityIndicators/reference/loadConfig.md),
[`validateConfig()`](https://amenin.github.io/HTSMobilityIndicators/reference/validateConfig.md),
[`run_processing()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_processing.md),
[`run_indicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_indicators.md)
