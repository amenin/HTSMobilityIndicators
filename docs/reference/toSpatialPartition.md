# Map spatial codes to a target territorial partition

Replaces spatial codes from the reference table's DTIR column with their
corresponding codes in the requested territorial partition.

## Usage

``` r
toSpatialPartition(x, target, space_ref)
```

## Arguments

- x:

  Vector of source spatial codes.

- target:

  Name of the target spatial partition column in the reference table.

- space_ref:

  Spatial reference table containing source and target partition codes.

## Value

Vector of spatial codes corresponding to the target partition.
