# Classify Individual Sequences

Executes the complete sequence classification workflow, including
sequence clustering, class assignment, enrichment with individual
socio-demographic information, computation of class profiles, and
extraction of representative trajectories.

## Usage

``` r
classifySequences(sequences_df, persons_df, socio_demographic_vars)
```

## Arguments

- sequences_df:

  Data frame containing individual activity or transport-mode intervals.
  Must include the columns required by
  [`performSequenceClustering()`](https://amenin.github.io/HTSMobilityIndicators/reference/performSequenceClustering.md).

- persons_df:

  Data frame containing individual-level information, including
  socio-demographic variables and expansion weights.

- socio_demographic_vars:

  Character vector containing the names of the socio-demographic
  variables to include in class profiles.

## Value

A list containing:

- sequences:

  Enriched sequence interval data frame, including individual class
  assignments and socio-demographic information.

- class_profiles:

  Weighted socio-demographic profiles for the entire population and for
  each identified class.

- representative:

  Representative trajectories extracted for each class and selection
  criterion.

## Details

The function currently performs clustering based on the `activity`
variable and extracts six classes.

Individual sequences are enriched by joining class assignments and
person-level information using `pcode`. The columns `TIRA`,
`moving_state`, and `hcode` are excluded from the enriched output.

Class profiles are computed using expansion weights. Representative
trajectories are extracted using the default criteria and coverage
settings of
[`extractRepresentativeTrajectories()`](https://amenin.github.io/HTSMobilityIndicators/reference/extractRepresentativeTrajectories.md).

## See also

[`performSequenceClustering()`](https://amenin.github.io/HTSMobilityIndicators/reference/performSequenceClustering.md),
[`extractSequenceClasses()`](https://amenin.github.io/HTSMobilityIndicators/reference/extractSequenceClasses.md),
[`summariseIndividualsProfiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/summariseIndividualsProfiles.md),
[`extractRepresentativeTrajectories()`](https://amenin.github.io/HTSMobilityIndicators/reference/extractRepresentativeTrajectories.md)
