# Expand activities into hourly intervals

Splits activity intervals into hourly records based on the departure
hour of the current trip and the arrival hour of the next trip. Uses
hour 29 as the end boundary for the last activity of the day.

## Usage

``` r
expandActivitiesToHourlyIntervals(config)
```

## Arguments

- config:

  Project configuration loaded from a YAML file.

## Value

Saves one hourly activity dataset per configured spatial partition in
the intermediate data directory.

## Details

Maps activity destinations to each configured spatial partition.

## See also

[`addInitialHomeActivities()`](https://amenin.github.io/HTSMobilityIndicators/reference/addInitialHomeActivities.md)
