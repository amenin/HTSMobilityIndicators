# Perform Sequence Clustering

Converts individual activity or transport-mode intervals into sequences,
calculates dissimilarities using the DHD method, and performs
hierarchical clustering using Ward's method.

## Usage

``` r
performSequenceClustering(sequences_df, sequence_column)
```

## Arguments

- sequences_df:

  Data frame containing individual sequence intervals. Must include
  `pcode`, `start`, `end`, and the categorical variable to be used for
  sequence construction.

- sequence_column:

  Character string specifying the name of the column containing the
  sequence categories (e.g. `"activity"` or `"transport_mode"`).

## Value

A list containing:

- sequences:

  TraMineR sequence object, with one sequence per individual.

- distance:

  DHD dissimilarity matrix between individual sequences.

- clustering:

  Hierarchical clustering result produced by
  [`cluster::agnes()`](https://rdrr.io/pkg/cluster/man/agnes.html) using
  Ward's method.

## Details

Intervals where `start` is greater than `end` are excluded. The unique
category values are used to define the sequence alphabet. Sequences are
converted from SPELL to STS format before being processed by TraMineR.

## See also

[`extractSequenceClasses()`](https://amenin.github.io/HTSMobilityIndicators/reference/extractSequenceClasses.md),
[`extractRepresentativeTrajectories()`](https://amenin.github.io/HTSMobilityIndicators/reference/extractRepresentativeTrajectories.md)
