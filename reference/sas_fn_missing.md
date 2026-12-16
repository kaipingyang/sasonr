# SAS `MISSING(numeric-expression | character-expression)`

1 if the value is missing (blank for character), else 0. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric or character value. A number is missing if it is `.` or a
    special missing value (`.A` to `.Z`, `._`); a character value is
    missing if it is blank.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Blank character values and special missing values (.A-.Z, .\_) are
missing; `is.na()` knows neither.

## Character NA

A character `NA` counts as the blank value `" "`: sasonr has no
character missing value apart from blank, so `NA_character_` gives the
result of a blank argument, element by element. A numeric `NA` is the
numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is
the blank value in a character argument and the numeric missing value in
a numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## See also

Other special functions: `sas_fn_band()`, `sas_fn_blshift()`,
`sas_fn_bnot()`, `sas_fn_bor()`, `sas_fn_brshift()`, `sas_fn_bxor()`,
`sas_fn_exist()`, `sas_fn_input()`, `sas_fn_inputc()`,
`sas_fn_inputn()`, `sas_fn_nvalid()`, `sas_fn_prxchange()`,
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# MISSING: each call is explained above it and followed by its result

# MISSING returns 1 for the missing value (.).
sas_fn_missing(NA_real_) # missing(.) = 1
#> [1] 1

# Special missing values such as .A also count as missing.
sas_fn_missing(sas_missing(".A")) # missing(.A) = 1
#> [1] 1

# 0 is a valid number, so the result is 0.
sas_fn_missing(0) # missing(0) = 0
#> [1] 0

# For a character argument a blank string counts as missing.
sas_fn_missing(" ") # missing('') = 1
#> [1] 1

# A string with any nonblank character is not missing.
sas_fn_missing(" a") # missing(' a') = 0
#> [1] 0
```
