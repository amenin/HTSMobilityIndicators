# Complete hourly presence data

Adds missing expected hourly intervals for each observed combination of
spatial sector and, optionally, category.

## Usage

``` r
completeHourlyData(
  data,
  value_col,
  category_col = NULL,
  sector_col = "destination",
  expected_hours = 4:28
)
```

## Arguments

- data:

  Data frame containing hourly presence records.

- value_col:

  Character string specifying the indicator column in which missing
  values should be replaced with zero.

- category_col:

  Optional character string specifying a category column.

- sector_col:

  Character string specifying the spatial sector column.

- expected_hours:

  Numeric vector containing the expected hourly interval start values.
  Defaults to hours 4 through 28.

## Value

A data frame containing the completed hourly intervals.

## Details

Missing values in the specified indicator column are replaced with zero.
The end of each hourly interval is set to one hour after its start.

Only combinations of sectors and categories already present in the input
data are completed.
