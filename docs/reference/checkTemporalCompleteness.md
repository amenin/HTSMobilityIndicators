# Check the temporal completeness of presence data

Checks whether all expected hourly intervals are represented for each
combination of spatial sector and, optionally, category.

## Usage

``` r
checkTemporalCompleteness(
  data,
  category_col = NULL,
  sector_col = "destination",
  expected_hours = 4:28
)
```

## Arguments

- data:

  Data frame containing hourly presence records.

- category_col:

  Optional character string specifying a category column.

- sector_col:

  Character string specifying the spatial sector column.

- expected_hours:

  Numeric vector containing the expected hourly interval start values.
  Defaults to hours 4 through 28.

## Value

A logical value: `TRUE` if all expected intervals are present for every
observed sector/category combination, and `FALSE` otherwise.

## Details

The expected intervals are defined by the `expected_hours` argument. The
check considers only sectors and categories already present in the input
data.
