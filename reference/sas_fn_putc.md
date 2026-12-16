# SAS `PUTC(source, format <, w>)`

Writes a character value with a format given at run time. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character value to format.

  - fmt:
    
    Character format name given as a string, e.g. '$upcase3.'.

  - w:
    
    Optional numeric width that overrides the format width.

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
`sas_fn_inputn()`, `sas_fn_missing()`, `sas_fn_nvalid()`,
`sas_fn_prxchange()`, `sas_fn_prxmatch()`, `sas_fn_prxparse()`,
`sas_fn_put()`, `sas_fn_putn()`

## Examples

``` r
# PUTC: each call is explained above it and followed by its result

# PUTC applies a character format given as a string; $5. pads 'abc' to width 5.
sas_fn_putc("abc", "$5.") # putc('abc', '$5.') = "abc"
#> [1] "abc  "

# The $UPCASE3. format writes the value in upper case.
sas_fn_putc("abc", "$upcase3.") # putc('abc', '$upcase3.') = "ABC"
#> [1] "ABC"

# $HEX6. writes 616263 (two hex digits per character); a new variable gets the
# length of the first argument (3), so SAS stores 616.
substr(sas_fn_putc("abc", "$hex6."), 1, 3) # putc('abc', '$hex6.') = "616"
#> [1] "616"

# The format $3. writes only the first 3 characters.
sas_fn_putc("abcdef", "$3.") # putc('abcdef', '$3.') = "abc"
#> [1] "abc"
```
