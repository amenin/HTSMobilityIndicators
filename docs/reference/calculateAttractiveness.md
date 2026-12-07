# Calculate the attractiveness indicator

Measures the relative attractiveness of each spatial sector based on the
number of movers visiting it over the survey day, compared with its
resident population and the corresponding ratio for the whole territory.

## Usage

``` r
calculateAttractiveness(population_df, hourly_trips_df)
```

## Arguments

- population_df:

  Data frame containing the estimated population of each spatial sector.
  Must include `sector` and `population` columns.

- hourly_trips_df:

  Data frame containing hourly trip records for movers. Must include
  `pcode`, `coem`, `destination`, `start` and `end`.

## Value

A data frame containing the spatial sector identifier (`destination`)
and its attractiveness value.

## Details

The indicator is calculated as:

\$\$A_s = \frac{V_s}{P_s} \times \frac{P\_{total}}{V\_{total}}\$\$

where:

- `V_s` is the weighted number of distinct movers visiting sector `s`.

- `P_s` is the estimated resident population of sector `s`.

- `P_total` is the estimated population of the whole territory.

- `V_total` is the weighted number of distinct movers visiting the
  territory, each counted only once.

A value greater than 1 indicates that the sector attracts a relatively
larger number of visitors than its resident population would suggest. A
value below 1 indicates the opposite.

Only movers are considered. People who stayed at home throughout the
survey day are therefore excluded from the visitor counts.

## See also

[`getMobilityCounts()`](https://amenin.github.io/HTSMobilityIndicators/reference/getMobilityCounts.md)
