# SAS `INPUTN(source, informat <, w <, d>>)`

Reads a numeric value with an informat given at run time. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - s:
    
    Character source value to read.

  - fmt:
    
    Numeric informat name given as a string, e.g. 'comma8.'.

  - w:
    
    Optional numeric width that overrides the informat width.

  - d:
    
    Optional number of decimal places that overrides the informat's.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which
base R has no counterpart for.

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
`sas_fn_missing()`, `sas_fn_nvalid()`, `sas_fn_prxchange()`,
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# INPUT: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# Read the text '123' with the 8. informat.
sas_fn_inputn("123", "8.") # input('123',8.) = 123
#> [1] 123

# Without a decimal point in the text, the informat 4.2 places two implied
# decimals: 12.34.
sas_fn_inputn("1234", "4.2") # input('1234',4.2) = 12.34
#> [1] 12.34

# A decimal point in the text overrides the informat's decimals.
sas_fn_inputn("12.34", "5.1") # input('12.34',5.1) = 12.34
#> [1] 12.34

# COMMA8. ignores the thousands separator.
sas_fn_inputn("1,234", "comma8.") # input('1,234',comma8.) = 1234
#> [1] 1234

# COMMA5. reads a value in parentheses as negative.
sas_fn_inputn("(12)", "comma5.") # input('(12)',comma5.) = -12
#> [1] -12
```
