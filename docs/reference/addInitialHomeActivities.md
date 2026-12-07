# Add initial home-activity records

Inserts an initial activity record for each person, representing their
presence at home before the first recorded trip. The record starts at
04:00 and ends at the first trip's departure time.

## Usage

``` r
addInitialHomeActivities(config)
```

## Arguments

- config:

  Project configuration loaded from a YAML file.

## Value

Saves `trips_with_home_activity.rds` in the intermediate data directory.
Does not return a data frame.

## See also

[`expandActivitiesToHourlyIntervals()`](https://amenin.github.io/HTSMobilityIndicators/reference/expandActivitiesToHourlyIntervals.md)
