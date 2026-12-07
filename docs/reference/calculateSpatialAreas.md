# Calculate spatial partition surface areas

Transforms geometries to a projected coordinate reference system and
calculates polygon areas in square meters and square kilometers.

## Usage

``` r
calculateSpatialAreas(sf, crs = 2154)
```

## Arguments

- sf:

  Simple features object containing polygon geometries.

- crs:

  Projected coordinate reference system used for area calculation.
  Defaults to EPSG:2154 (Lambert-93).

## Value

A data frame containing polygon identifiers (`code`, `name`) and surface
areas (`sqm`, `sqkm`).

## Note

EPSG:2154 is suitable for metropolitan France. For other territories,
provide an appropriate projected CRS. The CRS can be configured through
the YAML configuration file.
