# Prepare trips as hourly intervals

Assigns trips to hourly intervals based on their departure and arrival
hour and maps their destinations to each configured spatial partition.
When `flows` is `TRUE`, also maps and retains origin sectors to support
origin-destination flow analysis.

## Usage

``` r
expandTripsToHourlyIntervals(config, flows = FALSE)
```

## Arguments

- config:

  Project configuration loaded from a YAML file.

- flows:

  Logical. If `TRUE`, preserves origin and destination sectors and trip
  identifiers for OD flow calculations. Defaults to `FALSE`.

## Value

Saves one dataset per configured spatial partition:
`hourly_trip_intervals` when `flows = FALSE`, or `hourly_od_flows` when
`flows = TRUE`.
