# Calculate general presence

Counts the weighted number of people present in spatial sectors over
time.

## Usage

``` r
calculateGeneralPresence(
  hourly_activities_df,
  aggregate_time = FALSE,
  aggregate_space = FALSE
)
```

## Arguments

- hourly_activities_df:

  Data frame containing hourly activity records. Must include `pcode`,
  `coem`, `destination`, `start` and `end`.

- aggregate_time:

  Logical. If `TRUE`, aggregates presence over the whole day. Otherwise,
  retains hourly intervals.

- aggregate_space:

  Logical. If `TRUE`, aggregates presence across all spatial sectors.
  Otherwise, retains sector-level results.

## Value

A data frame containing the presence count and the spatial and temporal
dimensions selected for the calculation.

## Details

Presence can be calculated for each sector and hourly interval,
aggregated over the day, aggregated across the whole territory, or
aggregated across both space and time.

The calculation uses activity records, which represent where people are
present during the survey day. It therefore includes people who stayed
at home throughout the day.

## See also

[`getMobilityCounts()`](https://amenin.github.io/HTSMobilityIndicators/reference/getMobilityCounts.md)
