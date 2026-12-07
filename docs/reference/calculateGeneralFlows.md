# Calculate general origin-destination flows

Computes origin-destination flow matrices without distinguishing between
activities or transport modes. Matrices can be calculated separately for
each hourly interval or aggregated across the entire day.

## Usage

``` r
calculateGeneralFlows(hourly_trips_df, aggregate_time = FALSE)
```

## Arguments

- hourly_trips_df:

  A data frame containing hourly trip records, including origin and
  destination sectors and survey weights.

- aggregate_time:

  Logical. If `TRUE`, calculates one matrix aggregating all time
  intervals. If `FALSE`, calculates one matrix per hourly interval.

## Value

A list of data frames containing flow matrices and their temporal
aggregation information. Each matrix is stored in a list-column.

## See also

[`aggregateODFlows()`](https://amenin.github.io/HTSMobilityIndicators/reference/aggregateODFlows.md),
[`createFlowMatrix()`](https://amenin.github.io/HTSMobilityIndicators/reference/createFlowMatrix.md)
