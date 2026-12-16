# SAS `KSUBSTR(string, position <, length>)`

Extracts a substring, counting positions and the length in characters.
See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format. A value with bytes outside ASCII is not
    supported (fails loud): the length of a variable that takes its
    length from `KSUBSTR()` is not implemented for such values.

  - pos:
    
    Starting character, an integer from 1 to the number of characters of
    `x`; a missing, smaller or larger position writes a note and sets
    the error flag.

  - len:
    
    Optional number of characters; when omitted the rest of the string
    is returned. A length running past the end returns the rest of the
    string; a missing or nonpositive length is invalid (blank result).

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

An invalid position or length gives a blank result, sets `_ERROR_` and
writes a NOTE (a nonpositive length also an ERROR); unlike `SUBSTR()`, a
missing or nonpositive length does not return the rest, and a length
past the end writes no NOTE. Arguments of magnitude between 32767 and
1E300, and lengths between 0 and 1, are not supported (fail loud). The
result length is that of the source. `SUBSTR()` counts bytes,
`KSUBSTR()` counts characters, as `substr()` does.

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
`sas_fn_klength()`, `sas_fn_left()`, `sas_fn_length()`,
`sas_fn_lengthc()`, `sas_fn_lengthm()`, `sas_fn_lengthn()`,
`sas_fn_lowcase()`, `sas_fn_notalnum()`, `sas_fn_notalpha()`,
`sas_fn_notdigit()`, `sas_fn_notlower()`, `sas_fn_notprint()`,
`sas_fn_notpunct()`, `sas_fn_notspace()`, `sas_fn_notupper()`,
`sas_fn_propcase()`, `sas_fn_quote()`, `sas_fn_rank()`,
`sas_fn_repeat()`, `sas_fn_reverse()`, `sas_fn_right()`,
`sas_fn_scan()`, `sas_fn_strip()`, `sas_fn_substr()`,
`sas_fn_substrn()`, `sas_fn_translate()`, `sas_fn_transtrn()`,
`sas_fn_tranwrd()`, `sas_fn_trim()`, `sas_fn_trimn()`,
`sas_fn_upcase()`, `sas_fn_verify()`, `sas_fn_whichc()`

## Examples

``` r
# KSUBSTR: each call is explained above it and followed by its result

# Three characters from position 2.
sas_fn_ksubstr("abcdef", 2, 3) # ksubstr('abcdef',2,3) = "bcd"
#> [1] "bcd"

# A position beyond the end is invalid
# (blank result, NOTE and _ERROR_ = 1 in a DATA step).
sas_fn_ksubstr("abcdef", 7) # ksubstr('abcdef',7) = ""
#> Warning: NOTE: Argument 2 to function KSUBSTR('abcdef',7) is invalid.
#> [1] ""
```
