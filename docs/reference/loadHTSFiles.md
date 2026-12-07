# Load all configured HTS input files

Reads all input files specified in the dataset configuration. Files
belonging to the same input type are merged into a single data frame.

## Usage

``` r
loadHTSFiles(config)
```

## Arguments

- config:

  A configuration list containing an `input_files` section. Each entry
  must be named after its input type and contain one or more file paths.

## Value

A named list of data frames. Each element corresponds to an input file
type, such as `trips`, `households`, `persons`, or `legs`.

## Details

Iterates over the configured input file types and delegates file reading
and merging to
[`mergeHtsFiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/mergeHtsFiles.md).

## See also

[`mergeHtsFiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/mergeHtsFiles.md)
