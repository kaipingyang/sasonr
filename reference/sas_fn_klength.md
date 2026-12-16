# SAS `KLENGTH(string)`

Number of characters up to the last non-blank character. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format. The result excludes trailing blanks; it is
    0 for a blank string.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

sasonr character values have a fixed length and are padded with blanks;
trailing blanks do not count in comparisons. `LENGTH()` counts bytes,
`KLENGTH()` counts characters, as `nchar()` does. For a blank value
`LENGTH()` returns 1 and `KLENGTH()` returns 0.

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
# KLENGTH: each call is explained above it and followed by its result

# KLENGTH counts characters without trailing blanks: 3.
sas_fn_klength("abc  ") # klength('abc  ') = 3
#> [1] 3

# A character outside ASCII counts once, while LENGTH counts its bytes
# (in a UTF-8 session).
if (isTRUE(l10n_info()[["UTF-8"]])) {
  x <- "\u00e9t\u00e9"
  print(sas_fn_klength(x)) # 3
  print(sas_fn_length(x)) # 5
}
#> [1] 3
#> [1] 5
```
