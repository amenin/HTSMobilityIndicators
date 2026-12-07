# Get variable mappings from the configuration

Retrieves variable mappings, optionally restricted to a specific input
table.

## Usage

``` r
getVariableMapping(config, table_name = NULL)
```

## Arguments

- config:

  A configuration list containing a `variables_mapping` section.

- table_name:

  Optional character string identifying the table whose mappings should
  be retrieved, such as `trips`, `households`, `persons`, or `legs`.
  Defaults to `NULL`.

## Value

A list of variable mappings for the requested table, or the complete
mapping if `table_name` is `NULL`. Returns `NULL` if no variable
mappings are configured.
