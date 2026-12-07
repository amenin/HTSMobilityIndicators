# Calculate hourly mobility rate

Computes the share of the daily weighted count occurring in each time
interval. The denominator is the total daily count, calculated
separately for each destination sector or across the whole spatial area
when `aggregate_space = TRUE`.

## Usage

``` r
calculateMobilityRate(
  hourly_flows_df,
  counting_unit = "trips",
  aggregate_time = FALSE,
  aggregate_space = FALSE
)
```

## Arguments

- hourly_flows_df:

  Data frame containing hourly origin-destination flows.

- counting_unit:

  Counting unit: `"trips"` or `"movers"`.

- aggregate_time:

  Logical; whether to aggregate over time.

- aggregate_space:

  Logical; whether to aggregate over spatial units.

## Value

A data frame containing the mobility rate for each time interval and
spatial unit, as applicable.
