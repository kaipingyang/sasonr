# Finalize a DuckDB SAS macro result in R

Thin R boundary gate for DuckDB macros that return a struct:

  - Plain vectors pass through unchanged.

  - `{value, miss_code}` structs decode SAS special missing codes (such
    as `.I` / `.M` from `DIVIDE`) back into IEEE NaN payloads without
    recomputing.

  - `{value, invalid}` structs evaluate only the sparse rows flagged
    `invalid = TRUE` through the R function layer (`sas_rt_fcall()` /
    `sas_fn_*()`), preserving log NOTEs, `_ERROR_` and strict-mode gates
    without recomputing valid rows.

  - Structs carrying both `miss_code` and `invalid` decode `miss_code`
    first and then finalize `invalid = TRUE` rows in R.

## Usage

``` r
sql_macro_finalize(
  fn,
  res,
  args = list(),
  .at = NULL,
  .exact = TRUE,
  .len = NULL
)
```

## Arguments

  - fn:
    
    SAS function name (case-insensitive, e.g. `"DIVIDE"`, `"MDY"`).

  - res:
    
    Result column returned by DuckDB (vector or struct data frame).

  - args:
    
    List of R argument vectors (used only for rows where `invalid` is
    `TRUE`).

  - .at:
    
    Optional source location `c(line, col)` for log NOTEs.

  - .exact:
    
    Passed to `sas_rt_fcall()`.

  - .len:
    
    Optional target character length forwarded to functions that accept
    `.len` (such as `CAT`, `CATS`, `CATT`, `CATX`).

## Value

A vector of SAS values matching the R function layer.
