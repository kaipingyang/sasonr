# SAS `DEQUOTE(string)`

Removes matching quotation marks. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format. If it starts with a quotation mark, the
    quoted part is returned with doubled quotes undoubled and the rest
    discarded; otherwise it is returned unchanged.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

sasonr character values have a fixed length and are padded with blanks;
trailing blanks do not count in comparisons. R strings have no fixed
length.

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
`sas_fn_countc()`, `sas_fn_countw()`, `sas_fn_find()`, `sas_fn_findc()`,
`sas_fn_findw()`, `sas_fn_first()`, `sas_fn_ifc()`, `sas_fn_index()`,
`sas_fn_indexc()`, `sas_fn_indexw()`, `sas_fn_klength()`,
`sas_fn_ksubstr()`, `sas_fn_left()`, `sas_fn_length()`,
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
# DEQUOTE: each call is explained above it and followed by its result

# DEQUOTE removes the enclosing double quotation marks.
sas_fn_dequote("\"abc\"") # dequote('"abc"') = "abc"
#> [1] "abc"

# Inside single quotes a doubled quote '' stands for one quote, so the result
# is a'b.
sas_fn_dequote("'a''b'") # dequote("'a''b'") = "a'b"
#> [1] "a'b"

# A string that does not start with a quotation mark is returned unchanged.
sas_fn_dequote("abc") # dequote('abc') = "abc"
#> [1] "abc"

# Text after the closing quotation mark is discarded, so only 'ab' remains.
sas_fn_dequote("\"ab\"cd") # dequote('"ab"cd') = "ab"
#> [1] "ab"
```
