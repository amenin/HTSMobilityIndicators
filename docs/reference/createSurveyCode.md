# Create household and person survey identifiers

Generates a household identifier (`hcode`) from the pulling zone, record
identifier and sample number. When a person column is present, also
generates a person identifier (`pcode`).

## Usage

``` r
createSurveyCode(data)
```

## Arguments

- data:

  Survey dataset containing the record identifier, pulling zone and
  sample number, and optionally person number.

## Value

Dataset with generated household and, when applicable, person
identifiers.
