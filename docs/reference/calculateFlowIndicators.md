# Calculate all flow indicators

Computes general flows and category-specific flows (by activity and
transport mode), using both hourly and daily temporal aggregation.

## Usage

``` r
calculateFlowIndicators(hourly_trips_df)
```

## Arguments

- hourly_trips_df:

  A data frame containing hourly trip records, including person
  identifiers, trip information, origin and destination sectors, survey
  weights, activities and transport modes.

## Value

A data frame combining all flow results. Each row represents a temporal
aggregation and, when applicable, a category. Flow matrices are stored
in a list-column.

## See also

[`calculateGeneralFlows()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateGeneralFlows.md),
[`calculateFlowsByCategory()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateFlowsByCategory.md)
