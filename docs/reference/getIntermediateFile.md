# Load an intermediate dataset

Resolves the path of a file in the configured intermediate output
directory and reads it if it exists.

## Usage

``` r
getIntermediateFile(config, filename)
```

## Arguments

- config:

  Configuration list used to resolve the intermediate output directory.

- filename:

  Name of the intermediate file, including its extension.

## Value

The contents of the file, or `NULL` if the file does not exist.

## See also

[`saveIntermediateFile()`](https://amenin.github.io/HTSMobilityIndicators/reference/saveIntermediateFile.md)
