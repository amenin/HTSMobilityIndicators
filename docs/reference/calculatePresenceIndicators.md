# Calculate presence indicators

Calculates and combines presence indicators across spatial and temporal
aggregation levels, including attractiveness, fluctuation, density,
general presence, and presence by activity or transport mode.

## Usage

``` r
calculatePresenceIndicators(
  sectors_surface_df,
  population_df,
  hourly_activities_df,
  hourly_trips_df
)
```

## Arguments

- sectors_surface_df:

  Data frame containing spatial sector areas.

- population_df:

  Data frame containing population data.

- hourly_activities_df:

  Data frame containing hourly activity intervals.

- hourly_trips_df:

  Data frame containing hourly trip intervals.

## Value

A data frame containing the calculated indicators in long format, with
indicator type, value, category, and aggregation metadata.
