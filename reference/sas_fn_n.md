# SAS `N(argument-1 <, ..., argument-n>)`

Number of non-missing values. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Numeric values. `.` and special missing values are not counted.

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
`sas_fn_mean()`, `sas_fn_median()`, `sas_fn_min()`, `sas_fn_nmiss()`,
`sas_fn_ordinal()`, `sas_fn_pctl()`, `sas_fn_range()`,
`sas_fn_skewness()`, `sas_fn_smallest()`, `sas_fn_std()`,
`sas_fn_stderr()`, `sas_fn_sum()`, `sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# N: each call is explained above it and followed by its result

# N counts the nonmissing numeric arguments: 2.
sas_fn_n(1, NA_real_, 3) # n(1, ., 3) = 2
#> [1] 2

# All arguments are missing, so the count is 0.
sas_fn_n(NA_real_, NA_real_) # n(., .) = 0
#> [1] 0

# The special missing value .A is not counted.
sas_fn_n(sas_missing(".A"), 1) # n(.A, 1) = 1
#> [1] 1

# 0 is a nonmissing value, so it is counted.
sas_fn_n(0) # n(0) = 1
#> [1] 1
```
