# Map transport mode codes to descriptions

Replaces transport mode codes with their corresponding descriptions
using the configured transport mode reference table. Missing codes are
treated as zero before mapping.

## Usage

``` r
mapTransportModesValues(data, config)
```

## Arguments

- data:

  Transport leg dataset.

- config:

  Configuration used to load the transport mode reference.

## Value

Dataset with mapped transport mode descriptions.
