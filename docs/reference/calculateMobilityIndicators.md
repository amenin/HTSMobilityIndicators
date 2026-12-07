# Calculate mobility indicators

Computes mobility rates and attribute shares for the specified counting
units (e.g. trips or movers). Attribute shares are calculated for
activity categories and transport modes, using all combinations of
spatial and temporal aggregation. Mobility rates are calculated with
time disaggregated, either per destination sector or for the whole
spatial area.

## Usage

``` r
calculateMobilityIndicators(hourly_flows_df, objects)
```

## Arguments

- hourly_flows_df:

  Data frame containing hourly origin-destination flows.

- objects:

  Character vector specifying the counting units to process.

## Value

A data frame combining all calculated indicators, with their metadata
and values in a common `value` column.
