# SAS `SUBSTR(string, position <, length>)`

Extracts a substring. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format.

  - pos:
    
    Starting position, an integer from 1 to the length of `x`; a
    missing, smaller or larger position writes a note and sets the error
    flag. In a UTF-8 session positions count bytes: a character outside
    ASCII takes two to four positions.

  - len:
    
    Optional number of bytes; when omitted the rest of the string is
    returned. A length running past the end returns the rest of the
    string; a missing or nonpositive length is invalid (blank result). A
    start or end inside a multi-byte character is not supported (fails
    loud).

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Invalid positions or lengths set `_ERROR_` and write a NOTE; the result
length is that of the source. `SUBSTR()` counts bytes, `substr()` counts
characters (see `KSUBSTR()`). SUBSTR on the left of `=` with a value
that has bytes outside ASCII, and `%SYSFUNC(SUBSTR())` or PROC SQL calls
with such a value, are not supported.

## Character NA

A character `NA` counts as the blank value `" "`: sasonr has no
character missing value apart from blank, so `NA_character_` gives the
result of a blank argument, element by element. A numeric `NA` is the
numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is
the blank value in a character argument and the numeric missing value in
a numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## See also

Other character functions: `sas_fn_anyalnum()`, `sas_fn_anyalpha()`,
`sas_fn_anydigit()`, `sas_fn_anylower()`, `sas_fn_anyprint()`,
`sas_fn_anypunct()`, `sas_fn_anyspace()`, `sas_fn_anyupper()`,
`sas_fn_byte()`, `sas_fn_cat()`, `sas_fn_cats()`, `sas_fn_catt()`,
`sas_fn_catx()`, `sas_fn_char()`, `sas_fn_choosec()`,
`sas_fn_coalescec()`, `sas_fn_collate()`, `sas_fn_compare()`,
`sas_fn_compbl()`, `sas_fn_compress()`, `sas_fn_count()`,
`sas_fn_countc()`, `sas_fn_countw()`, `sas_fn_dequote()`,
`sas_fn_find()`, `sas_fn_findc()`, `sas_fn_findw()`, `sas_fn_first()`,
`sas_fn_ifc()`, `sas_fn_index()`, `sas_fn_indexc()`, `sas_fn_indexw()`,
`sas_fn_klength()`, `sas_fn_ksubstr()`, `sas_fn_left()`,
`sas_fn_length()`, `sas_fn_lengthc()`, `sas_fn_lengthm()`,
`sas_fn_lengthn()`, `sas_fn_lowcase()`, `sas_fn_notalnum()`,
`sas_fn_notalpha()`, `sas_fn_notdigit()`, `sas_fn_notlower()`,
`sas_fn_notprint()`, `sas_fn_notpunct()`, `sas_fn_notspace()`,
`sas_fn_notupper()`, `sas_fn_propcase()`, `sas_fn_quote()`,
`sas_fn_rank()`, `sas_fn_repeat()`, `sas_fn_reverse()`,
`sas_fn_right()`, `sas_fn_scan()`, `sas_fn_strip()`, `sas_fn_substrn()`,
`sas_fn_translate()`, `sas_fn_transtrn()`, `sas_fn_tranwrd()`,
`sas_fn_trim()`, `sas_fn_trimn()`, `sas_fn_upcase()`, `sas_fn_verify()`,
`sas_fn_whichc()`

## Examples

``` r
# SUBSTR: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# From position 2 to the end.
sas_fn_substr("abcdef", 2) # substr('abcdef',2) = "bcdef"
#> [1] "bcdef"

# Three characters from position 2.
sas_fn_substr("abcdef", 2, 3) # substr('abcdef',2,3) = "bcd"
#> [1] "bcd"

# A position beyond the end is invalid: blank result, NOTE and _ERROR_ = 1 in a
# DATA step.
sas_fn_substr("abcdef", 7) # substr('abcdef',7) = ""
#> Warning: NOTE: Invalid second argument to function SUBSTR.
#> [1] ""

# A length beyond the end: the rest of the string (with a NOTE and _ERROR_ = 1
# in a DATA step).
sas_fn_substr("abcdef", 2, 10) # substr('abcdef',2,10) = "bcdef"
#> Warning: NOTE: Invalid third argument to function SUBSTR.
#> [1] "bcdef"

# In a UTF-8 session positions count bytes: the first three bytes of a value
# with two-byte characters can be two characters.
if (isTRUE(l10n_info()[["UTF-8"]])) {
  x <- "\u00e9t\u00e9"
  print(sas_fn_substr(x, 1, 3)) # the first two characters of x
  print(sas_fn_length(sas_fn_substr(x, 1, 3))) # 3
}
#> [1] "ét"
#> [1] 3
```
