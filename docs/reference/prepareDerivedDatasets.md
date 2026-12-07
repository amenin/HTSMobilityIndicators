# Generate derived datasets for indicator calculation

Runs the processing steps required to prepare derived datasets:

- Estimates population by spatial partition.

- Adds initial home-activity records.

- Expands activities into hourly intervals.

- Prepares hourly trip intervals and OD flows.

- Derives combined activity and transport-mode sequences.

## Usage

``` r
prepareDerivedDatasets(config)
```

## Arguments

- config:

  Project configuration loaded from a YAML file.

## Value

Saves the derived datasets in the intermediate data directory.
