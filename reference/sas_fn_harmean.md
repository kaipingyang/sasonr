# SAS `HARMEAN(argument-1 <, ..., argument-n>)`

Harmonic mean. See the [SAS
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
`sas_fn_cv()`, `sas_fn_geomean()`, `sas_fn_kurtosis()`,
`sas_fn_largest()`, `sas_fn_max()`, `sas_fn_mean()`, `sas_fn_median()`,
`sas_fn_min()`, `sas_fn_n()`, `sas_fn_nmiss()`, `sas_fn_ordinal()`,
`sas_fn_pctl()`, `sas_fn_range()`, `sas_fn_skewness()`,
`sas_fn_smallest()`, `sas_fn_std()`, `sas_fn_stderr()`, `sas_fn_sum()`,
`sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# HARMEAN: each call is explained above it and followed by its result

# The harmonic mean is n divided by the sum of reciprocals: 3 / (1 + 0.5 +
# 0.25).
sas_fn_harmean(1, 2, 4) # harmean(1, 2, 4) = 1.71428571428571
#> [1] 1.714286

# Missing values are ignored: the harmonic mean of 2 and 2 is 2.
sas_fn_harmean(2, NA_real_, 2) # harmean(2, ., 2) = 2
#> [1] 2

# The harmonic mean of equal values is that value.
sas_fn_harmean(1, 1) # harmean(1, 1) = 1
#> [1] 1

# All arguments are missing, so the result is missing.
sas_fn_harmean(NA_real_, NA_real_) # harmean(., .) = .
#> [1] NA
```
