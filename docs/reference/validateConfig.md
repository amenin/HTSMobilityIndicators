# Validate an HTS dataset configuration

Checks that the configuration contains the required sections and fields
for processing an HTS dataset.

## Usage

``` r
validateConfig(config)
```

## Arguments

- config:

  A configuration list, typically returned by
  [`loadConfig()`](https://amenin.github.io/HTSMobilityIndicators/reference/loadConfig.md).

## Value

Logical. Returns `TRUE` if validation succeeds. Stops with an
informative error if required sections or fields are missing.

## Details

Checks the presence of:

- Dataset information (`name`, `area`).

- Required paths (`input`, `intermediate`, `output`, `shape`,
  `traminer`).

- Input file configurations (`trips`, `households`, `persons`, `legs`).

- Reference file configurations (`socio_demographics`, `activities`,
  `modes`, `space`).

- Variable mappings.

## See also

[`loadConfig()`](https://amenin.github.io/HTSMobilityIndicators/reference/loadConfig.md)
