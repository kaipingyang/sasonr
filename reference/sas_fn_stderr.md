# SAS `STDERR(argument-1, argument-2 <, ..., argument-n>)`

Standard error of the mean. See the [SAS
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
`sas_fn_skewness()`, `sas_fn_smallest()`, `sas_fn_std()`,
`sas_fn_sum()`, `sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# STDERR: each call is explained above it and followed by its result

# STDERR returns the standard error of the mean, the standard deviation divided
# by sqrt(n).
sas_fn_stderr(1, 2, 3, 4) # stderr(1, 2, 3, 4) = 0.645497224367903
#> [1] 0.6454972

# The standard deviation of 2 and 4 is sqrt(2), divided by sqrt(2) gives 1.
sas_fn_stderr(2, 4) # stderr(2, 4) = 1
#> [1] 1

# At least two nonmissing values are needed, so the result is missing.
sas_fn_stderr(5, NA_real_) # stderr(5, .) = .
#> [1] NA
```
