# Install SAS scalar macros on a DuckDB connection

Executes the `CREATE OR REPLACE TEMP MACRO` definitions from
`inst/duckdb/sas_macros.sql` on `con`, all in one submission.

## Usage

``` r
sql_macros_install(con)
```

## Arguments

  - con:
    
    A DBI DuckDB connection.

## Value

`con`, invisibly.
