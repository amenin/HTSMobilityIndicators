# Export flow indicators as JSON

Converts the matrix column of a flow indicators dataset into a
JSON-compatible representation and saves the result in the configured
output directory.

## Usage

``` r
saveFlowsAsJson(flows_df, config)
```

## Arguments

- flows_df:

  Data frame containing flow indicators. It must include a `matrix`
  column containing matrices with row names identifying the sectors.

- config:

  Configuration list used to resolve the output directory.

## Value

No return value. The JSON file is written to the configured output
directory as `flows_indicators.json`.

## Details

Each matrix is represented by its row names (`sectors`) and its row
values (`values`).

## See also

[`jsonlite::write_json()`](https://rdrr.io/pkg/jsonlite/man/read_json.html)
