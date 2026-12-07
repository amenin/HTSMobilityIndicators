# Define variables to retain in expanded interval datasets

Selects the columns to retain when preparing hourly interval datasets,
depending on whether trip and OD flow information is required.

## Usage

``` r
select_vars(trajet = FALSE, flows = FALSE)
```

## Arguments

- trajet:

  Logical. If `TRUE`, includes transport mode and activity information.
  Defaults to `FALSE`.

- flows:

  Logical. If `TRUE`, includes origin, destination and trip identifiers.
  Defaults to `FALSE`.

## Value

Character vector of column names.
