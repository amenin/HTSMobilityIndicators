# Summarise Individual Socio-Demographic Profiles

Computes weighted socio-demographic profiles for all individuals or for
a specific sequence class. The profiles describe the distribution of
socio-demographic characteristics using the survey expansion weights.

## Usage

``` r
summariseIndividualsProfiles(
  enriched_sequences_df,
  socio_demographic_vars,
  class = NULL
)
```

## Arguments

- enriched_sequences_df:

  Data frame containing individual sequence information, class
  assignments, socio-demographic variables, and expansion weights.

- socio_demographic_vars:

  Character vector containing the names of the socio-demographic columns
  to summarise.

- class:

  Optional character string specifying the class to summarise. If
  `NULL`, all individuals are included.

## Value

A tibble containing:

- aspect:

  Name of the socio-demographic variable.

- description:

  Category or value of the socio-demographic variable.

- count:

  Weighted count, calculated as the sum of `household_weight` for
  individuals belonging to the corresponding category.

- value:

  Weighted proportion of the category within its socio-demographic
  variable.

- class:

  Class used for the summarisation, or `NULL` when all individuals are
  included.

## Details

The input data are reshaped into a long format, grouped by
socio-demographic variable and category, and summarised using the
expansion weights. Proportions are calculated independently for each
socio-demographic variable.

Missing expansion weights are excluded from weighted counts.

## See also

[`classifySequences()`](https://amenin.github.io/HTSMobilityIndicators/reference/classifySequences.md)
