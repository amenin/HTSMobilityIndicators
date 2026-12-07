# Extract Representative Trajectories

Identifies representative sequences for each previously defined class
using different selection criteria from TraMineRextras.

## Usage

``` r
extractRepresentativeTrajectories(
  sequences,
  dhd,
  class_ref,
  criteria = c("freq", "density", "dist", "prob"),
  coverage = 0.25,
  pradius = 0.1
)
```

## Arguments

- sequences:

  TraMineR sequence object containing one sequence per individual. Row
  names must correspond to individual identifiers (`pcode`).

- dhd:

  Dissimilarity matrix between sequences, calculated using the DHD
  method.

- class_ref:

  Data frame associating each individual (`pcode`) with their previously
  assigned class (`class`).

- criteria:

  Character vector specifying the criteria used to select representative
  sequences. Supported values are `"freq"`, `"density"`, `"dist"` and
  `"prob"`.

- coverage:

  Minimum coverage required when selecting representative sequences
  within each class. Defaults to 0.25 (25%).

- pradius:

  Proximity radius used to determine whether sequences belong to a
  representative's neighbourhood. Defaults to 0.10.

## Value

A tibble containing one row per selected representative trajectory and
selection criterion, with the following columns:

- class:

  Class to which the representative trajectory belongs.

- pcode:

  Identifier of the individual whose sequence was selected as
  representative.

- criterion:

  Criterion used to select the representative.

- n_assigned:

  Number of sequences assigned to the representative.

- representation_pct:

  Percentage of individuals in the class represented by this trajectory
  (`n_assigned / n_class * 100`).

- n_neighbourhood:

  Number of sequences within the representative's proximity
  neighbourhood, as defined by `pradius`.

- mean_distance:

  Mean dissimilarity associated with the representative, according to
  TraMineR's statistics.

## Details

Representative trajectories are selected based on their ability to
represent the sequences within each class, subject to a minimum coverage
requirement.

The coverage parameter controls the minimum overall coverage targeted
when selecting a set of representatives within a class. It should not be
interpreted as a confidence score for an individual representative.

The `representation_pct` column measures the proportion of individuals
assigned to a representative. It is distinct from `n_neighbourhood`,
which measures the size of its proximity neighbourhood.
