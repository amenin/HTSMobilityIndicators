# Load an HTS dataset configuration

Reads a YAML configuration file and returns its contents as an R list.

## Usage

``` r
loadConfig(config_path)
```

## Arguments

- config_path:

  Character string. Path to the YAML configuration file.

## Value

A list containing the dataset configuration.

## Details

Loads the `yaml` package if necessary. Prints the configuration path and
dataset name after successful loading.

## See also

[`validateConfig()`](https://amenin.github.io/HTSMobilityIndicators/reference/validateConfig.md)
