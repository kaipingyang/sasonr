# SAS `STD(argument-1, argument-2 <, ..., argument-n>)`

Standard deviation. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Two or more numeric values (constants, variables or `OF` lists).
    Missing values, including special missing values, are ignored; if
    too few nonmissing values remain the result is missing.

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
`sas_fn_skewness()`, `sas_fn_smallest()`, `sas_fn_stderr()`,
`sas_fn_sum()`, `sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# STD: each call is explained above it and followed by its result

# STD returns the sample standard deviation (divisor n - 1).
sas_fn_std(1, 2, 3, 4) # std(1, 2, 3, 4) = 1.29099444873581
#> [1] 1.290994

# Missing values are ignored: the standard deviation of 5 and 7 is sqrt(2).
sas_fn_std(5, NA_real_, 7) # std(5, ., 7) = 1.4142135623731
#> [1] 1.414214

# At least two nonmissing values are needed, so the result is missing.
sas_fn_std(5, NA_real_) # std(5, .) = .
#> [1] NA

# The sample standard deviation of eight values.
sas_fn_std(2, 4, 4, 4, 5, 5, 7, 9) # std(2, 4, 4, 4, 5, 5, 7, 9) = 2.1380899352994
#> [1] 2.13809
```
