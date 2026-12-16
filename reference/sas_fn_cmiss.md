# SAS `CMISS(argument-1 <, ..., argument-n>)`

Number of missing arguments (numeric or character). See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Numeric or character values. A numeric value counts as missing if it
    is `.` or a special missing value; a character value counts if it is
    blank.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Missing arguments are ignored; the result is missing only when no
argument is non-missing. R summary functions return NA unless `na.rm =
TRUE`.

## Character NA

A character `NA` counts as the blank value `" "`: sasonr has no
character missing value apart from blank, so `NA_character_` gives the
result of a blank argument, element by element. A numeric `NA` is the
numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is
the blank value in a character argument and the numeric missing value in
a numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## See also

Other descriptive functions: `sas_fn_css()`, `sas_fn_cv()`,
`sas_fn_geomean()`, `sas_fn_harmean()`, `sas_fn_kurtosis()`,
`sas_fn_largest()`, `sas_fn_max()`, `sas_fn_mean()`, `sas_fn_median()`,
`sas_fn_min()`, `sas_fn_n()`, `sas_fn_nmiss()`, `sas_fn_ordinal()`,
`sas_fn_pctl()`, `sas_fn_range()`, `sas_fn_skewness()`,
`sas_fn_smallest()`, `sas_fn_std()`, `sas_fn_stderr()`, `sas_fn_sum()`,
`sas_fn_uss()`, `sas_fn_var()`

## Examples

``` r
# CMISS: each call is explained above it and followed by its result

# CMISS counts missing numeric or character arguments: . and the blank string
# '' are both missing, giving 2.
sas_fn_cmiss(1, NA_real_, "a", " ") # cmiss(1, ., 'a', '') = 2
#> [1] 2

# A special missing value such as .A counts as missing.
sas_fn_cmiss(sas_missing(".A")) # cmiss(.A) = 1
#> [1] 1

# Neither 'x' nor 2 is missing, so the count is 0.
sas_fn_cmiss("x", 2) # cmiss('x', 2) = 0
#> [1] 0
```
