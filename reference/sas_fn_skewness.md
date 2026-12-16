# SAS `SKEWNESS(argument-1, argument-2, argument-3 <, ..., argument-n>)`

Skewness. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Three or more numeric values. Missing values are ignored; with fewer
    than 3 nonmissing values or zero variance the result is missing.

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
`sas_fn_kurtosis()`, `sas_fn_largest()`, `sas_fn_max()`,
`sas_fn_mean()`, `sas_fn_median()`, `sas_fn_min()`, `sas_fn_n()`,
`sas_fn_nmiss()`, `sas_fn_ordinal()`, `sas_fn_pctl()`, `sas_fn_range()`,
`sas_fn_smallest()`, `sas_fn_std()`, `sas_fn_stderr()`, `sas_fn_sum()`,
`sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# SKEWNESS: each call is explained above it and followed by its result

# The sample skewness; the large value 10 gives a positive skew.
sas_fn_skewness(1, 2, 3, 10) # skewness(1, 2, 3, 10) = 1.76363261480389
#> [1] 1.763633

# Missing values are ignored; 1, 2, 3 are symmetric, so the skewness is 0.
sas_fn_skewness(1, 2, NA_real_, 3) # skewness(1, 2, ., 3) = 0
#> [1] 0

# The sample skewness of eight values.
sas_fn_skewness(2, 4, 4, 4, 5, 5, 7, 9) # skewness(2, 4, 4, 4, 5, 5, 7, 9) = 0.8184875533568
#> [1] 0.8184876

# Values with zero variance have no defined skewness, so the result is missing.
sas_fn_skewness(1, 1, 1) # skewness(1, 1, 1) = .
#> Warning: NOTE: Invalid argument to function SKEWNESS(1,1,1).
#> [1] NA
```
