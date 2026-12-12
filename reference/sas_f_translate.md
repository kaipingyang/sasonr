# SAS `TRANSLATE(source, to-1, from-1 <, ..., to-n, from-n>)`

Replaces characters. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format. This is the source.

  - ...:
    
    Pairs of character arguments to, from: each character of from is
    replaced by the character at the same position in to (blank if to is
    shorter). Several pairs may be given.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

SAS character values have a fixed length and are padded with blanks;
trailing blanks do not count in comparisons. R strings have no fixed
length.

## Character NA

A character `NA` counts as the blank value `" "`: SAS has no character
missing value apart from blank, so `NA_character_` gives the result of a
blank argument, element by element. A numeric `NA` is the numeric
missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the
blank value in a character argument and the numeric missing value in a
numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## See also

Other character functions: `sas_f_anyalnum()`, `sas_f_anyalpha()`,
`sas_f_anydigit()`, `sas_f_anylower()`, `sas_f_anyprint()`,
`sas_f_anypunct()`, `sas_f_anyspace()`, `sas_f_anyupper()`,
`sas_f_byte()`, `sas_f_cat()`, `sas_f_cats()`, `sas_f_catt()`,
`sas_f_catx()`, `sas_f_char()`, `sas_f_choosec()`, `sas_f_coalescec()`,
`sas_f_collate()`, `sas_f_compare()`, `sas_f_compbl()`,
`sas_f_compress()`, `sas_f_count()`, `sas_f_countc()`, `sas_f_countw()`,
`sas_f_dequote()`, `sas_f_find()`, `sas_f_findc()`, `sas_f_findw()`,
`sas_f_first()`, `sas_f_ifc()`, `sas_f_index()`, `sas_f_indexc()`,
`sas_f_indexw()`, `sas_f_klength()`, `sas_f_ksubstr()`, `sas_f_left()`,
`sas_f_length()`, `sas_f_lengthc()`, `sas_f_lengthm()`,
`sas_f_lengthn()`, `sas_f_lowcase()`, `sas_f_notalnum()`,
`sas_f_notalpha()`, `sas_f_notdigit()`, `sas_f_notlower()`,
`sas_f_notprint()`, `sas_f_notpunct()`, `sas_f_notspace()`,
`sas_f_notupper()`, `sas_f_propcase()`, `sas_f_quote()`, `sas_f_rank()`,
`sas_f_repeat()`, `sas_f_reverse()`, `sas_f_right()`, `sas_f_scan()`,
`sas_f_strip()`, `sas_f_substr()`, `sas_f_substrn()`,
`sas_f_transtrn()`, `sas_f_tranwrd()`, `sas_f_trim()`, `sas_f_trimn()`,
`sas_f_upcase()`, `sas_f_verify()`, `sas_f_whichc()`

## Examples

``` r
# TRANSLATE: each call is explained above it and followed by its result

# TRANSLATE(source, to, from) replaces each character of from by the character
# at the same position in to: a to x, b to y.
sas_f_translate("abcabc", "xy", "ab") # translate('abcabc', 'xy', 'ab') = "xycxyc"
#> [1] "xycxyc"

# Several to/from pairs may be given: a becomes X and b becomes Y.
sas_f_translate("abc", "X", "a", "Y", "b") # translate('abc', 'X', 'a', 'Y', 'b') = "XYc"
#> [1] "XYc"

# A from character that does not occur leaves the string unchanged.
sas_f_translate("abc", "x", "z") # translate('abc', 'x', 'z') = "abc"
#> [1] "abc"
```
