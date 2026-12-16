# SAS `KURTOSIS(argument-1, ..., argument-n)`

Kurtosis. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Four or more numeric values. Missing values are ignored; with fewer
    than 4 nonmissing values or zero variance the result is missing.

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
`sas_fn_largest()`, `sas_fn_max()`, `sas_fn_mean()`, `sas_fn_median()`,
`sas_fn_min()`, `sas_fn_n()`, `sas_fn_nmiss()`, `sas_fn_ordinal()`,
`sas_fn_pctl()`, `sas_fn_range()`, `sas_fn_skewness()`,
`sas_fn_smallest()`, `sas_fn_std()`, `sas_fn_stderr()`, `sas_fn_sum()`,
`sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# KURTOSIS: each call is explained above it and followed by its result

# KURTOSIS is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# KURTOSIS returns the sample excess kurtosis (about 0 for normal data); the
# outlier 10 makes it large.
sas_fn_kurtosis(1, 2, 3, 4, 10) # kurtosis(1, 2, 3, 4, 10) = 3.152
#> Warning: sasonr: function KURTOSIS is approximate
#> This warning is displayed once per session.
#> [1] 3.152

# The sample excess kurtosis of eight values.
sas_fn_kurtosis(2, 4, 4, 4, 5, 5, 7, 9) # kurtosis(2, 4, 4, 4, 5, 5, 7, 9) = 0.940625
#> [1] 0.940625

# Missing values are ignored.
sas_fn_kurtosis(1, 2, NA_real_, 3, 4, 8) # kurtosis(1, 2, ., 3, 4, 8) = 2.02101707637456
#> [1] 2.021017

# Values with zero variance have no defined kurtosis, so the result is missing.
sas_fn_kurtosis(1, 1, 1, 1) # kurtosis(1, 1, 1, 1) = .
#> Warning: NOTE: Invalid argument to function KURTOSIS(1,1,1,1).
#> [1] NA

options(old)
```
