# Clean raw HTS datasets

Loads and preprocesses HTS datasets by renaming variables, creating
survey identifiers, adding household weights, mapping reference values
and preparing the trips, persons and legs datasets. Saves intermediate
datasets and combines trips with their corresponding transport legs.

## Usage

``` r
cleanHTSFiles(config)
```

## Arguments

- config:

  Configuration containing input files, variable mappings, reference
  files and output paths.

## Value

A list of cleaned datasets.
