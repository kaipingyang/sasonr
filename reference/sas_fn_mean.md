# SAS `MEAN(argument-1 <, ..., argument-n>)`

Mean of the non-missing values. See the [SAS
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
`sas_fn_kurtosis()`, `sas_fn_largest()`, `sas_fn_max()`,
`sas_fn_median()`, `sas_fn_min()`, `sas_fn_n()`, `sas_fn_nmiss()`,
`sas_fn_ordinal()`, `sas_fn_pctl()`, `sas_fn_range()`,
`sas_fn_skewness()`, `sas_fn_smallest()`, `sas_fn_std()`,
`sas_fn_stderr()`, `sas_fn_sum()`, `sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# MEAN: each call is explained above it and followed by its result

# MEAN returns the arithmetic mean, 2.5.
sas_fn_mean(1, 2, 3, 4) # mean(1, 2, 3, 4) = 2.5
#> [1] 2.5

# Missing values are ignored: (1 + 3) / 2 = 2.
sas_fn_mean(1, NA_real_, 3) # mean(1, ., 3) = 2
#> [1] 2

# All arguments are missing, so the result is missing.
sas_fn_mean(NA_real_, NA_real_) # mean(., .) = .
#> [1] NA

# The special missing value .A is ignored, so the mean is 4.
sas_fn_mean(sas_missing(".A"), 4) # mean(.A, 4) = 4
#> [1] 4
```
