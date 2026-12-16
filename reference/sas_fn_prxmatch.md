# SAS `PRXMATCH(regular-expression-id | perl-regular-expression, source)`

Position of the first match of a Perl regular expression. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - re:
    
    Pattern identifier returned by PRXPARSE, or a Perl regular
    expression string in delimiters (e.g. '/b+/').

  - x:
    
    Character source string to search; the result is the position of the
    first match, or 0.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

  - session:
    
    A session from `sas_session()` that holds the PRXPARSE ids, for
    calls outside `sas_run()` (inside a run, the running session is
    used).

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
`sas_fn_prxchange()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# PRXMATCH: each call is explained above it and followed by its result

# PRXMATCH returns the position of the first match of the Perl regular
# expression /b+/: 2.
sas_fn_prxmatch("/b+/", "abbc") # prxmatch('/b+/', 'abbc') = 2
#> [1] 2

# There is no match, so the result is 0.
sas_fn_prxmatch("/z/", "abc") # prxmatch('/z/', 'abc') = 0
#> [1] 0

# The i option makes matching case-insensitive, so /B/i matches 'b' at position
# 2.
sas_fn_prxmatch("/B/i", "abc") # prxmatch('/B/i', 'abc') = 2
#> [1] 2

# ^ anchors the match at the start, and the string starts with a blank, so
# there is no match.
sas_fn_prxmatch("/^a/", " abc") # prxmatch('/^a/', ' abc') = 0
#> [1] 0
```
