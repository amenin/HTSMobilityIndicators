# Calculate attribute share

Computes the share of each attribute category (e.g. activity or
transport mode) within the total weighted count for the corresponding
spatial and temporal context. The denominator is calculated using the
same counting unit and aggregation settings as the category-specific
counts.

## Usage

``` r
calculateAttributeShare(
  hourly_flows_df,
  category_col,
  counting_unit = "trips",
  aggregate_time = FALSE,
  aggregate_space = FALSE
)
```

## Arguments

- hourly_flows_df:

  Data frame containing hourly origin-destination flows.

- category_col:

  Name of the column defining the attribute categories.

- counting_unit:

  Counting unit: `"trips"` or `"movers"`.

- aggregate_time:

  Logical; whether to aggregate over time.

- aggregate_space:

  Logical; whether to aggregate over spatial units.

## Value

A data frame containing the share of each attribute category within its
corresponding spatial and temporal context.
