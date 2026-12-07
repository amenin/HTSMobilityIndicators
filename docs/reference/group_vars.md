# Define grouping variables for interval processing

Builds the grouping variable names used when expanding trip records into
hourly intervals.

## Usage

``` r
group_vars(trajet = FALSE, flows = FALSE)
```

## Arguments

- trajet:

  Logical. If `TRUE`, includes the trip identifier. Defaults to `FALSE`.

- flows:

  Logical. If `TRUE`, groups by both origin and destination; otherwise,
  groups by destination only. Defaults to `FALSE`.

## Value

Character vector of grouping variable names.
