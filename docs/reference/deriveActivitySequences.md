# Derive activity sequences

Converts trip records into activity sequences, representing each
person's successive stays by their spatial location, activity and start
and end times expressed in minutes from the beginning of the survey day.

## Usage

``` r
deriveActivitySequences(config)
```

## Arguments

- config:

  Project configuration loaded from a YAML file.

## Value

A data frame containing person identifiers, locations, activity labels
and temporal boundaries.
