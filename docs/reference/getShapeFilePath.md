# Get the path to a shapefile

Checks and returns the path to a configured spatial partition shapefile.

## Usage

``` r
getShapeFilePath(config, partition_path)
```

## Arguments

- config:

  A configuration list.

- partition_path:

  Character string. Path to the shapefile, relative to the project root.

## Value

Character string containing the shapefile path.

## Details

Stops if the specified shapefile does not exist.
