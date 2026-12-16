# SAS `ORDINAL(k, argument-1 <, ..., argument-n>)`

k-th smallest value (missing values first). See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - k:
    
    Positive integer rank from 1 to the number of values; 1 returns the
    smallest.

  - ...:
    
    Numeric values; missing values are kept and sort lowest, so they can
    be returned.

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
`sas_fn_nmiss()`, `sas_fn_pctl()`, `sas_fn_range()`,
`sas_fn_skewness()`, `sas_fn_smallest()`, `sas_fn_std()`,
`sas_fn_stderr()`, `sas_fn_sum()`, `sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# ORDINAL: each call is explained above it and followed by its result

# ORDINAL(k, ...) returns the k-th smallest argument, counting missing values
# as smallest: the 2nd of 5, 1, 3 is 3.
sas_fn_ordinal(2, 5, 1, 3) # ordinal(2, 5, 1, 3) = 3
#> [1] 3

# Missing values sort lowest, so the smallest of ., 2 is the missing value.
sas_fn_ordinal(1, NA_real_, 2) # ordinal(1, ., 2) = .
#> [1] NA

# The 3rd smallest of 3, 1, 2 is 3.
sas_fn_ordinal(3, 3, 1, 2) # ordinal(3, 3, 1, 2) = 3
#> [1] 3
```
