# Derive combined activity and transport-mode sequences

Combines activity and transport-mode sequences into a unified
chronological representation of each person's stays and movements.
Missing activity and transport-mode values are replaced with
corresponding stay and movement labels.

## Usage

``` r
deriveCategoriesSequences(config)
```

## Arguments

- config:

  Project configuration loaded from a YAML file.

## Value

Saves `category_sequences.rds` in the intermediate data directory.
