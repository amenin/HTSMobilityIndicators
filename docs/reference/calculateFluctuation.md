# Calculate the presence fluctuation indicator

Measures the variation in the number of people present in each spatial
sector relative to its estimated resident population.

## Usage

``` r
calculateFluctuation(
  population_df,
  hourly_activities_df,
  aggregate_time = FALSE
)
```

## Arguments

- population_df:

  Data frame containing the estimated population of each spatial sector.
  Must include `sector` and `population` columns.

- hourly_activities_df:

  Data frame containing hourly activity records. Must include `pcode`,
  `coem`, `destination`, `start` and `end`.

- aggregate_time:

  Logical. If `TRUE`, aggregates presence over the whole day for each
  sector. Otherwise, calculates the indicator for each hourly interval.

## Value

A data frame containing the spatial sector identifier and the
fluctuation value, with temporal columns when time is disaggregated.

## Details

The fluctuation rate is calculated as:

\$\$F\_{s,t} = \frac{V\_{s,t} - P_s}{P_s}\$\$

where:

- `V_s,t` is the weighted number of people present in sector `s` during
  time interval `t`.

- `P_s` is the estimated resident population of sector `s`.

When time is aggregated, the indicator represents the daily presence
relative to the resident population. Otherwise, it is calculated for
each hourly interval.

The activity dataset includes people who stayed at home throughout the
survey day, so their presence is included in the calculation.

## See also

[`getMobilityCounts()`](https://amenin.github.io/HTSMobilityIndicators/reference/getMobilityCounts.md)
