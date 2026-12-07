# Validate and repair spatial geometries

Checks polygon geometries for validity and attempts to repair invalid
geometries using st_make_valid() and, if necessary, st_buffer(0).

## Usage

``` r
repairSpatialGeometries(sf)
```

## Arguments

- sf:

  Simple features object containing spatial geometries.

## Value

Simple features object with validated or repaired geometries.
