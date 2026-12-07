# Read a dataset from a file

Reads a dataset from a CSV or RDS file. The file format is determined
from its extension.

## Usage

``` r
readFile(file_path)
```

## Arguments

- file_path:

  Character string containing the path to the file.

## Value

The contents of the file. CSV files are read as a data frame using
[`readr::read_csv()`](https://readr.tidyverse.org/reference/read_delim.html),
while other files are read using
[`readRDS()`](https://rdrr.io/r/base/readRDS.html).
