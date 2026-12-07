# Load a reference dataset

Resolves the path of a reference file from the configuration and reads
its contents.

## Usage

``` r
loadReferenceFile(config, ref_type)
```

## Arguments

- config:

  Configuration list containing the reference file paths.

- ref_type:

  Name identifying the reference file to load.

## Value

The contents of the reference file, read as a data frame for CSV files
or as an R object for RDS files.

## See also

[`readFile()`](https://amenin.github.io/HTSMobilityIndicators/reference/readFile.md)
