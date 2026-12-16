# SAS `MAX(argument-1 <, ..., argument-n>)`

Largest non-missing value. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    One or more numeric values (constants, variables or `OF` lists).
    Missing values, including special missing values, are ignored; if
    all are missing the result is missing.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Missing arguments are ignored; the result is missing only when no
argument is non-missing. R summary functions return NA unless `na.rm =
TRUE`.

## See also

Other descriptive functions: `sas_fn_cmiss()`, `sas_fn_css()`,
`sas_fn_cv()`, `sas_fn_geomean()`, `sas_fn_harmean()`,
`sas_fn_kurtosis()`, `sas_fn_largest()`, `sas_fn_mean()`,
`sas_fn_median()`, `sas_fn_min()`, `sas_fn_n()`, `sas_fn_nmiss()`,
`sas_fn_ordinal()`, `sas_fn_pctl()`, `sas_fn_range()`,
`sas_fn_skewness()`, `sas_fn_smallest()`, `sas_fn_std()`,
`sas_fn_stderr()`, `sas_fn_sum()`, `sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# MAX: each call is explained above it and followed by its result

# MAX returns the largest argument, 5.
sas_fn_max(1, 5, 3) # max(1, 5, 3) = 5
#> [1] 5

# Missing values are ignored, so the result is 2.
sas_fn_max(NA_real_, 2) # max(., 2) = 2
#> [1] 2

# All arguments are missing, so the result is missing.
sas_fn_max(NA_real_, NA_real_) # max(., .) = .
#> [1] NA

# Special missing values such as .A are ignored as well.
sas_fn_max(sas_missing(".A"), 1) # max(.A, 1) = 1
#> [1] 1

# The special missing value .B is ignored, so -1 is the largest value.
sas_fn_max(-1, sas_missing(".B")) # max(-1, .B) = -1
#> [1] -1
```
