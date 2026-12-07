# Complete and standardize person information

Filters persons according to their moving state, maps socio-demographic
reference values, renames mapped variables, removes duplicate persons
and groups ages into broader categories.

## Usage

``` r
completePersonInfo(data, config)
```

## Arguments

- data:

  Person survey dataset.

- config:

  Configuration containing variable mappings and reference files.

## Value

Dataset containing one record per person with standardized
socio-demographic information.
