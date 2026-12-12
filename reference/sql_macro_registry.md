# Registry of SAS scalar macros for DuckDB

Returns a data frame describing every DuckDB scalar macro in
`inst/duckdb/sas_macros.sql`: the SAS function name (`fn`), DuckDB macro
name (`macro`), argument types (`arg_types`) and status (`"exact"` or
`"pending"`).

## Usage

``` r
sql_macro_registry()
```

## Value

A data frame with columns `fn`, `macro`, `arg_types`, `status`.
