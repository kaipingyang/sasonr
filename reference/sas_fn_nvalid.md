# SAS `NVALID(string <, validvarname>)`

1 if the string is a valid SAS variable name. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string to check as a SAS variable name; trailing blanks
    are ignored.

  - opt:
    
    Optional naming rules: 'V7' (default) requires a letter or
    underscore first, then letters, digits or underscores, up to 32
    characters; 'ANY' accepts any 1 to 32 characters; 'UPCASE' is V7
    with uppercase letters only; 'NLITERAL' accepts V7 names and name
    literals such as 'my var'n.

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
`sas_fn_inputn()`, `sas_fn_missing()`, `sas_fn_prxchange()`,
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# NVALID: each call is explained above it and followed by its result

# NVALID returns 1 if the string is a valid SAS variable name; under the
# default V7 rules 'abc' is valid.
sas_fn_nvalid("abc") # nvalid('abc') = 1
#> [1] 1

# A V7 name cannot start with a digit, so the result is 0.
sas_fn_nvalid("1abc") # nvalid('1abc') = 0
#> [1] 0

# V7 names cannot contain blanks, so 'my var' is not valid.
sas_fn_nvalid("my var", "v7") # nvalid('my var', 'v7') = 0
#> [1] 0

# Option 'any' accepts any characters (1 to 32 bytes), including blanks.
sas_fn_nvalid("my var", "any") # nvalid('my var', 'any') = 1
#> [1] 1

# Option 'nliteral' accepts V7 names as well as name literals such as 'my
# var'n; '_x1' is a V7 name.
sas_fn_nvalid("_x1", "nliteral") # nvalid('_x1', 'nliteral') = 1
#> [1] 1
```
