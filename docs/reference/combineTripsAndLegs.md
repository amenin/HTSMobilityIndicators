# Combine trips and transport legs

Enriches trip records with their corresponding transport leg information
by joining both datasets using household, person and leg identifiers.

## Usage

``` r
combineTripsAndLegs(trips, legs)
```

## Arguments

- trips:

  Trip survey dataset.

- legs:

  Transport leg survey dataset.

## Value

A dataset combining trip and transport leg information.
