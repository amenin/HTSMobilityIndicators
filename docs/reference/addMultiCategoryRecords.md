# Add records for trips with multiple categories

Identifies trips associated with more than one distinct category and
adds an additional record for each such trip, using the specified
multi-category value. Original category records are retained.

## Usage

``` r
addMultiCategoryRecords(data, category_col, multi_value)
```

## Arguments

- data:

  A data frame containing hourly trip records.

- category_col:

  The name of the column containing the categories to examine (e.g.
  `"activity"` or `"transport_mode"`).

- multi_value:

  The category value assigned to trips associated with multiple distinct
  categories (e.g. `"multipurpose"` or `"multimodal"`).

## Value

A data frame containing the original records and the additional
multi-category records.
