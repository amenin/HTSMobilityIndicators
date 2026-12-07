# Extract Sequence Classes

Assigns individuals to clusters by cutting a previously computed
hierarchical clustering tree into a specified number of classes.

## Usage

``` r
extractSequenceClasses(seq, clustering, nb_classes)
```

## Arguments

- seq:

  TraMineR sequence object. Row names must correspond to individual
  identifiers (`pcode`).

- clustering:

  Hierarchical clustering object produced by
  [`cluster::agnes()`](https://rdrr.io/pkg/cluster/man/agnes.html).

- nb_classes:

  Integer specifying the number of classes to extract.

## Value

A tibble containing:

- pcode:

  Identifier of the individual.

- class:

  Assigned class, labelled as `classe.1`, `classe.2`, etc.

## Details

Class assignments are obtained using
[`stats::cutree()`](https://rdrr.io/r/stats/cutree.html). Individuals
are returned in dendrogram order, which can be useful when displaying or
exploring the clustering results.

## See also

[`performSequenceClustering()`](https://amenin.github.io/HTSMobilityIndicators/reference/performSequenceClustering.md),
[`extractRepresentativeTrajectories()`](https://amenin.github.io/HTSMobilityIndicators/reference/extractRepresentativeTrajectories.md)
