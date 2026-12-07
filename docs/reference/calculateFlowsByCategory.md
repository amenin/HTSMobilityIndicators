# Calculate category-specific origin-destination flows

Computes origin-destination flow matrices grouped by a specified
category, such as activity or transport mode. Trips associated with
multiple distinct categories retain their individual category records
and receive an additional record classified using the corresponding
multi-category value. Matrices can be calculated separately for each
hourly interval or aggregated across the entire day.

## Usage

``` r
calculateFlowsByCategory(
  hourly_trips_df,
  category_col,
  multi_value,
  aggregate_time = FALSE
)
```

## Arguments

- hourly_trips_df:

  A data frame containing hourly trip records, including origin and
  destination sectors, survey weights, and category information.

- category_col:

  The name of the column used to group flows by category (e.g.
  `"activity"` or `"transport_mode"`).

- multi_value:

  The category value assigned to trips associated with multiple distinct
  categories (e.g. `"multipurpose"` or `"multimodal"`).

- aggregate_time:

  Logical. If `TRUE`, calculates matrices aggregated across all time
  intervals. If `FALSE`, calculates matrices separately for each hourly
  interval.

## Value

A list of data frames containing category-specific flow matrices,
category information, and temporal aggregation information. Each matrix
is stored in a list-column.

## See also

[`addMultiCategoryRecords()`](https://amenin.github.io/HTSMobilityIndicators/reference/addMultiCategoryRecords.md),
[`aggregateODFlows()`](https://amenin.github.io/HTSMobilityIndicators/reference/aggregateODFlows.md),
[`createFlowMatrix()`](https://amenin.github.io/HTSMobilityIndicators/reference/createFlowMatrix.md)
