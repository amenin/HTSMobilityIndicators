# Run activity sequence classification

Loads the prepared activity sequences and person datasets, samples 10%
of the distinct individuals, and classifies their activity sequences
using their configured socio-demographic variables.

## Usage

``` r
run_sequences_classification(config)
```

## Arguments

- config:

  Configuration list containing the socio-demographic variable mappings
  and output paths.

## Value

No return value. Writes the following files to the output directory:

- individual_sequences.csv:

  Classified individual sequences.

- class_demographic_profiles.csv:

  Demographic profiles of the sequence classes.

- representative_trajectories.csv:

  Representative trajectories for the sequence classes.

## Details

Exports the resulting individual sequences, class demographic profiles,
and representative trajectories as CSV files.

Sampling is performed using a fixed random seed (`123`) to ensure
reproducibility. Classification is delegated to
[`classifySequences()`](https://amenin.github.io/HTSMobilityIndicators/reference/classifySequences.md).

## See also

[`classifySequences()`](https://amenin.github.io/HTSMobilityIndicators/reference/classifySequences.md)
