# SAS `VAR(argument-1, argument-2 <, ..., argument-n>)`

Variance. See the [SAS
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
`sas_fn_stderr()`, `sas_fn_sum()`, `sas_fn_uss()`

## Examples

``` r
# VAR: each call is explained above it and followed by its result

# VAR returns the sample variance (divisor n - 1).
sas_fn_var(1, 2, 3, 4) # var(1, 2, 3, 4) = 1.66666666666667
#> [1] 1.666667

# Missing values are ignored: the variance of 5 and 7 is 2.
sas_fn_var(5, NA_real_, 7) # var(5, ., 7) = 2
#> [1] 2

# At least two nonmissing values are needed, so the result is missing.
sas_fn_var(5, NA_real_) # var(5, .) = .
#> [1] NA
```
