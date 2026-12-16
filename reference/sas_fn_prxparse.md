# SAS `PRXPARSE(perl-regular-expression)`

Compiles a Perl regular expression. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - re:
    
    Perl regular expression in delimiters, e.g. '/a+/i' or a
    substitution 's/a/b/'; options such as i follow the closing
    delimiter.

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
`sas_fn_prxchange()`, `sas_fn_prxmatch()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# PRXPARSE: each call is explained above it and followed by its result

# Outside sas_run() the PRXPARSE ids are kept in an explicit session.
s <- sas_session()

# PRXPARSE compiles a Perl regular expression and returns a numeric pattern
# identifier; the first one is 1.
sas_fn_prxparse("/a+/", session = s) # prxparse('/a+/') = 1
#> [1] 1

# Each further PRXPARSE call gets the next identifier, 2.
sas_fn_prxparse("/b/i", session = s) # prxparse('/b/i') = 2
#> [1] 2
```
