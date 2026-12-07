# Calculate weighted mobility counts

Calculates weighted counts of trips or distinct movers for the specified
grouping variables. For movers, each person is counted only once within
each group. Counts are weighted using the survey expansion coefficient
(`household_weight`).

## Usage

``` r
getMobilityCounts(data, counting_unit, group_vars)
```
