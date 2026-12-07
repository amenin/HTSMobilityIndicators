# Assign trips to pulling sectors

Converts trip origin and destination codes into pulling sectors and
retains only trips whose origin and destination are inside the study
territory.

## Usage

``` r
toPullingSectors(data, config)
```

## Arguments

- data:

  Trip dataset.

- config:

  Configuration used to load the spatial reference data.

## Value

Dataset containing trips within the study territory, with origin and
destination expressed as pulling sectors.
