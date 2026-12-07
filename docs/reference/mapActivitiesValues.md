# Map trip purposes to activity descriptions

Converts departure and arrival purpose codes into activity descriptions
using the configured activity reference table.

## Usage

``` r
mapActivitiesValues(data, config)
```

## Arguments

- data:

  Trip dataset.

- config:

  Configuration used to load the activity reference.

## Value

Dataset with `activity_before` and `activity` columns.
