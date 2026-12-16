# SAS `NMISS(argument-1 <, ..., argument-n>)`

Number of missing numeric values. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Numeric values. `.` and special missing values such as `.A` are
    counted as missing.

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
`sas_fn_ordinal()`, `sas_fn_pctl()`, `sas_fn_range()`,
`sas_fn_skewness()`, `sas_fn_smallest()`, `sas_fn_std()`,
`sas_fn_stderr()`, `sas_fn_sum()`, `sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# NMISS: each call is explained above it and followed by its result

# NMISS counts the missing numeric arguments: 1.
sas_fn_nmiss(1, NA_real_, 3) # nmiss(1, ., 3) = 1
#> [1] 1

# The special missing values .A and ._ count as missing, 0 does not: 2.
sas_fn_nmiss(sas_missing(".A"), sas_missing("._"), 0) # nmiss(.A, ._, 0) = 2
#> [1] 2

# No argument is missing, so the count is 0.
sas_fn_nmiss(1, 2) # nmiss(1, 2) = 0
#> [1] 0
```
