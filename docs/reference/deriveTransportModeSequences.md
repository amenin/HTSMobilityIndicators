# Derive transport-mode sequences

Converts trip and transport-leg records into transport-mode sequences,
with start and end times expressed in minutes from the beginning of the
survey day.

## Usage

``` r
deriveTransportModeSequences(config)
```

## Arguments

- config:

  Project configuration loaded from a YAML file.

## Value

A data frame containing person identifiers, transport modes and temporal
boundaries.
