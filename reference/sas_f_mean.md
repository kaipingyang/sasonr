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

Other descriptive functions: `sas_f_cmiss()`, `sas_f_css()`,
`sas_f_cv()`, `sas_f_geomean()`, `sas_f_harmean()`, `sas_f_kurtosis()`,
`sas_f_largest()`, `sas_f_max()`, `sas_f_median()`, `sas_f_min()`,
`sas_f_n()`, `sas_f_nmiss()`, `sas_f_ordinal()`, `sas_f_pctl()`,
`sas_f_range()`, `sas_f_skewness()`, `sas_f_smallest()`, `sas_f_std()`,
`sas_f_stderr()`, `sas_f_sum()`, `sas_f_uss()`, `sas_f_var()`

## Examples

``` r
# MEAN: each call is explained above it and followed by its result

# MEAN returns the arithmetic mean, 2.5.
sas_f_mean(1, 2, 3, 4) # mean(1, 2, 3, 4) = 2.5
#> [1] 2.5

# Missing values are ignored: (1 + 3) / 2 = 2.
sas_f_mean(1, NA_real_, 3) # mean(1, ., 3) = 2
#> [1] 2

# All arguments are missing, so the result is missing.
sas_f_mean(NA_real_, NA_real_) # mean(., .) = .
#> [1] NA

# The special missing value .A is ignored, so the mean is 4.
sas_f_mean(sas_missing(".A"), 4) # mean(.A, 4) = 4
#> [1] 4
```
