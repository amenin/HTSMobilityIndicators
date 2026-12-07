# Save an intermediate dataset

Saves a dataset as an RDS file in the configured intermediate output
directory. Optionally, also exports the dataset as a CSV file.

## Usage

``` r
saveIntermediateFile(data, config, filename, csv = FALSE)
```

## Arguments

- data:

  Data frame or R object to save.

- config:

  Configuration list used to resolve the output directory.

- filename:

  Base filename, without the file extension.

- csv:

  Logical. If `TRUE`, also saves the dataset as a CSV file. Defaults to
  `FALSE`.

## Value

No return value. The function saves the dataset to disk.
