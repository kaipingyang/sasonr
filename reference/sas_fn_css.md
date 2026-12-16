# SAS `CSS(argument-1 <, ..., argument-n>)`

Corrected sum of squares. See the [SAS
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

Other descriptive functions: `sas_fn_cmiss()`, `sas_fn_cv()`,
`sas_fn_geomean()`, `sas_fn_harmean()`, `sas_fn_kurtosis()`,
`sas_fn_largest()`, `sas_fn_max()`, `sas_fn_mean()`, `sas_fn_median()`,
`sas_fn_min()`, `sas_fn_n()`, `sas_fn_nmiss()`, `sas_fn_ordinal()`,
`sas_fn_pctl()`, `sas_fn_range()`, `sas_fn_skewness()`,
`sas_fn_smallest()`, `sas_fn_std()`, `sas_fn_stderr()`, `sas_fn_sum()`,
`sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# CSS: each call is explained above it and followed by its result

# CSS is the corrected sum of squares about the mean (2.5): 2.25 + 0.25 + 0.25
# + 2.25 = 5.
sas_fn_css(1, 2, 3, 4) # css(1, 2, 3, 4) = 5
#> [1] 5

# Missing values are ignored; the mean of 1 and 3 is 2, so CSS = 1 + 1 = 2.
sas_fn_css(1, NA_real_, 3) # css(1, ., 3) = 2
#> [1] 2

# A single value equals its own mean, so CSS is 0.
sas_fn_css(5) # css(5) = 0
#> [1] 0

# All arguments are missing, so the result is missing.
sas_fn_css(NA_real_, NA_real_) # css(., .) = .
#> [1] NA
```
