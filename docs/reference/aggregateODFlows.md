# Aggregate origin-destination flows

Aggregates survey weights to calculate flows between origin and
destination sectors. Optionally, flows can be grouped by category and/or
aggregated across the entire day.

## Usage

``` r
aggregateODFlows(data, category_col = NULL, aggregate_time = FALSE)
```

## Arguments

- data:

  A data frame containing hourly trip records, including origin and
  destination sectors, survey weights, and temporal information.

- category_col:

  Optional name of the column used to group flows by category. Defaults
  to `NULL`, meaning that flows are not split by category.

- aggregate_time:

  Logical. If `TRUE`, aggregates flows across all time intervals. If
  `FALSE`, preserves the hourly intervals.

## Value

A data frame containing aggregated flows, with origin sector,
destination sector, flow value, and, when applicable, temporal and
category information.
