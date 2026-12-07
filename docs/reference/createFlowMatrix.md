# Create an origin-destination flow matrix

Converts aggregated origin-destination flows into a square matrix. Rows
represent origin sectors, columns represent destination sectors, and
cell values represent the corresponding flow weights. Missing
origin-destination pairs are assigned a value of zero.

## Usage

``` r
createFlowMatrix(od_flows_df)
```

## Arguments

- od_flows_df:

  A data frame containing aggregated origin-destination flows, with
  `origin`, `destination`, and `flow` columns.

## Value

A square numeric matrix representing the origin-destination flows.
