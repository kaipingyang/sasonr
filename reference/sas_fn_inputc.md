# SAS `INPUTC(source, informat <, w>)`

Reads a character value with an informat given at run time. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - s:
    
    Character source value to read.

  - fmt:
    
    Character informat name given as a string, e.g. '$upcase3.'.

  - w:
    
    Optional numeric width that overrides the informat width.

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
`sas_fn_exist()`, `sas_fn_input()`, `sas_fn_inputn()`,
`sas_fn_missing()`, `sas_fn_nvalid()`, `sas_fn_prxchange()`,
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# INPUTC: each call is explained above it and followed by its result

# INPUTC reads a character value with a character informat that is given as a
# string.
sas_fn_inputc("abc", "$3.") # inputc('abc', '$3.') = "abc"
#> [1] "abc"

# The $UPCASE informat converts the value to upper case.
sas_fn_inputc("abc", "$upcase3.") # inputc('abc', '$upcase3.') = "ABC"
#> [1] "ABC"

# The width 3 in $3. reads only the first 3 characters.
sas_fn_inputc("abcdef", "$3.") # inputc('abcdef', '$3.') = "abc"
#> [1] "abc"

# The optional third argument overrides the informat width: $CHAR. with width 2
# reads 'ab'.
sas_fn_inputc("abcdef", "$char.", 2) # inputc('abcdef', '$char.', 2) = "ab"
#> [1] "ab"
```
