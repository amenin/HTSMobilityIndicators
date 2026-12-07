# Calculate presence by category

Counts the weighted number of people associated with each category in a
given spatial and temporal context.

## Usage

``` r
calculatePresenceByCategory(
  reference_df,
  category_col,
  aggregate_time = FALSE,
  aggregate_space = FALSE
)
```

## Arguments

- reference_df:

  Data frame containing hourly activity or trip records. Must include
  `pcode`, `coem`, `destination`, `start`, `end` and the specified
  category column.

- category_col:

  Character string specifying the column containing the activity or
  transport-mode categories.

- aggregate_time:

  Logical. If `TRUE`, aggregates presence over the whole day. Otherwise,
  retains hourly intervals.

- aggregate_space:

  Logical. If `TRUE`, aggregates presence across all spatial sectors.
  Otherwise, retains sector-level results.

## Value

A data frame containing the category-specific presence counts and the
spatial and temporal dimensions selected for the calculation.

## Details

Categories can describe activities performed at a location or transport
modes used during trips. A person can contribute to multiple categories:
their survey weight is counted in each category in which they appear.

The input dataset determines the meaning of the resulting indicator:
activity records describe presence at locations, while trip records
describe movements between locations.

## See also

[`getMobilityCounts()`](https://amenin.github.io/HTSMobilityIndicators/reference/getMobilityCounts.md)
