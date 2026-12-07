# Group presence data by spatial and temporal dimensions

Groups a data frame according to the requested temporal aggregation
level. Spatial sectors are always retained.

## Usage

``` r
conditionalTemporalGroupBy(data, aggregate_time)
```

## Arguments

- data:

  Data frame containing presence records.

- aggregate_time:

  Logical. If `TRUE`, groups records by spatial sector only. Otherwise,
  also groups by hourly interval.

## Value

A grouped data frame.

## Details

When time is aggregated, records are grouped by spatial sector.
Otherwise, they are grouped by spatial sector and hourly interval.
