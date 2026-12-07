# Calculate the presence density indicator

Estimates the density of people present in each spatial sector,
expressed as the number of people per square kilometer.

## Usage

``` r
calculateDensity(
  sectors_surface_df,
  hourly_activities_df,
  aggregate_time = FALSE
)
```

## Arguments

- sectors_surface_df:

  Data frame containing the surface area of each spatial sector. Must
  include `code` and `sqkm` columns.

- hourly_activities_df:

  Data frame containing hourly activity records. Must include `pcode`,
  `coem`, `destination`, `start` and `end`.

- aggregate_time:

  Logical. If `TRUE`, aggregates presence over the whole day for each
  sector. Otherwise, calculates the indicator for each hourly interval.

## Value

A data frame containing the spatial sector identifier and the presence
density, with temporal columns when time is disaggregated.

## Details

Density is calculated by dividing the weighted number of people present
in a sector by its surface area.

When time is aggregated, the indicator represents the daily presence
density. Otherwise, it is calculated for each hourly interval.

The activity dataset includes people who stayed at home throughout the
survey day, so their presence is included in the calculation.

## See also

[`getMobilityCounts()`](https://amenin.github.io/HTSMobilityIndicators/reference/getMobilityCounts.md)
