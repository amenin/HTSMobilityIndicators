# Group presence data by spatial and temporal dimensions

Creates groups according to the requested spatial and temporal
aggregation levels.

## Usage

``` r
conditionalSpatioTemporalGroupBy(
  data,
  aggregate_time = FALSE,
  aggregate_space = FALSE
)
```

## Arguments

- data:

  Data frame containing presence records.

- aggregate_time:

  Logical. If `TRUE`, removes the temporal dimension from the grouping.

- aggregate_space:

  Logical. If `TRUE`, removes the spatial dimension from the grouping.

## Value

A grouped or ungrouped data frame, depending on the requested
aggregation levels.

## Details

The resulting grouping is:

- Sector and time interval when neither dimension is aggregated.

- Sector when time is aggregated.

- Time interval when space is aggregated.

- No grouping when both dimensions are aggregated.
