# SAS `PRXCHANGE(perl-regular-expression, times, source)`

Substitutes with a Perl regular expression. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - re:
    
    Pattern identifier from PRXPARSE or a Perl substitution string
    's/pattern/replacement/' (capture groups referenced as $1, $2).

  - times:
    
    Number of matches to replace; -1 replaces all matches.

  - x:
    
    Character source string.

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
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# PRXCHANGE: each call is explained above it and followed by its result

# Times -1 applies the Perl substitution s/a/X/ to every match.
sas_fn_prxchange("s/a/X/", -1, "banana") # prxchange('s/a/X/', -1, 'banana') = "bXnXnX"
#> [1] "bXnXnX"

# Times 1 replaces only the first match.
sas_fn_prxchange("s/a/X/", 1, "banana") # prxchange('s/a/X/', 1, 'banana') = "bXnana"
#> [1] "bXnana"

# The capture groups $1 and $2 swap the two words.
sas_fn_prxchange("s/(\\w+) (\\w+)/$2 $1/", -1, "hello world") # prxchange('s/(\w+) (\w+)/$2 $1/', -1, 'hello world') = "world hello"
#> [1] "world hello"

# The i option after the pattern makes matching case-insensitive.
sas_fn_prxchange("s/x/y/i", -1, "XxX") # prxchange('s/x/y/i', -1, 'XxX') = "yyy"
#> [1] "yyy"
```
