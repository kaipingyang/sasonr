# SAS `GEOMEAN(argument-1 <, ..., argument-n>)`

Geometric mean. See the [SAS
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
`sas_fn_cv()`, `sas_fn_harmean()`, `sas_fn_kurtosis()`,
`sas_fn_largest()`, `sas_fn_max()`, `sas_fn_mean()`, `sas_fn_median()`,
`sas_fn_min()`, `sas_fn_n()`, `sas_fn_nmiss()`, `sas_fn_ordinal()`,
`sas_fn_pctl()`, `sas_fn_range()`, `sas_fn_skewness()`,
`sas_fn_smallest()`, `sas_fn_std()`, `sas_fn_stderr()`, `sas_fn_sum()`,
`sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# GEOMEAN: each call is explained above it and followed by its result

# GEOMEAN is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# The geometric mean of 1, 2 and 4 is the cube root of 8, which is 2.
sas_fn_geomean(1, 2, 4) # geomean(1, 2, 4) = 2
#> Warning: sasonr: function GEOMEAN is approximate
#> This warning is displayed once per session.
#> [1] 2

# Missing values are ignored: the geometric mean of 1 and 9 is 3.
sas_fn_geomean(1, NA_real_, 9) # geomean(1, ., 9) = 3
#> [1] 3

# If any value is zero, the geometric mean is 0.
sas_fn_geomean(0, 4) # geomean(0, 4) = 0
#> [1] 0

# All arguments are missing, so the result is missing.
sas_fn_geomean(NA_real_, NA_real_) # geomean(., .) = .
#> [1] NA

options(old)
```
