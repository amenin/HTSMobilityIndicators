# Read and merge HTS SPSS files

Reads one or more SPSS files and combines their observations into a
single data frame when multiple files are provided.

## Usage

``` r
mergeHtsFiles(file_paths)
```

## Arguments

- file_paths:

  Character vector containing the paths to SPSS (`.sav`) files.

## Value

A data frame containing the observations from all input files. If only
one file is provided, returns its contents without merging.

## Details

Each file is read using
[`foreign::read.spss()`](https://rdrr.io/pkg/foreign/man/read.spss.html)
with `to.data.frame = TRUE`. Multiple data frames are combined row-wise
using
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html).
Columns missing from individual files are filled with `NA`.

## See also

[`loadHTSFiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/loadHTSFiles.md)
