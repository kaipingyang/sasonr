# SAS `ANYALPHA(string <, start>)`

Position of the first alphabetic character. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string to search. A numeric value is first converted to
    character with the BEST12. format.

  - start:
    
    Optional numeric start position, default 1. A positive value
    searches rightwards from that position; a negative value searches
    leftwards (towards the beginning) from position |start|, starting at
    the end of the string if |start| exceeds the length. 0, or a
    positive start beyond the end of the string, gives 0.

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

Other character functions: `sas_f_anyalnum()`, `sas_f_anydigit()`,
`sas_f_anylower()`, `sas_f_anyprint()`, `sas_f_anypunct()`,
`sas_f_anyspace()`, `sas_f_anyupper()`, `sas_f_byte()`, `sas_f_cat()`,
`sas_f_cats()`, `sas_f_catt()`, `sas_f_catx()`, `sas_f_char()`,
`sas_f_choosec()`, `sas_f_coalescec()`, `sas_f_collate()`,
`sas_f_compare()`, `sas_f_compbl()`, `sas_f_compress()`,
`sas_f_count()`, `sas_f_countc()`, `sas_f_countw()`, `sas_f_dequote()`,
`sas_f_find()`, `sas_f_findc()`, `sas_f_findw()`, `sas_f_first()`,
`sas_f_ifc()`, `sas_f_index()`, `sas_f_indexc()`, `sas_f_indexw()`,
`sas_f_klength()`, `sas_f_ksubstr()`, `sas_f_left()`, `sas_f_length()`,
`sas_f_lengthc()`, `sas_f_lengthm()`, `sas_f_lengthn()`,
`sas_f_lowcase()`, `sas_f_notalnum()`, `sas_f_notalpha()`,
`sas_f_notdigit()`, `sas_f_notlower()`, `sas_f_notprint()`,
`sas_f_notpunct()`, `sas_f_notspace()`, `sas_f_notupper()`,
`sas_f_propcase()`, `sas_f_quote()`, `sas_f_rank()`, `sas_f_repeat()`,
`sas_f_reverse()`, `sas_f_right()`, `sas_f_scan()`, `sas_f_strip()`,
`sas_f_substr()`, `sas_f_substrn()`, `sas_f_translate()`,
`sas_f_transtrn()`, `sas_f_tranwrd()`, `sas_f_trim()`, `sas_f_trimn()`,
`sas_f_upcase()`, `sas_f_verify()`, `sas_f_whichc()`

## Examples

``` r
# ANYALPHA: each call is explained above it and followed by its result

# The first alphabetic character is 'a' at position 3.
sas_f_anyalpha("12ab") # anyalpha('12ab') = 3
#> [1] 3

# The string contains only digits, so the result is 0.
sas_f_anyalpha("123") # anyalpha('123') = 0
#> [1] 0

# Start 3 searches rightwards from position 3 and finds only digits, so the
# result is 0.
sas_f_anyalpha("ab12", 3) # anyalpha('ab12', 3) = 0
#> [1] 0

# Negative start -4 searches leftwards from position 4: the first letter found
# is 'b' at position 2.
sas_f_anyalpha("ab12", -4) # anyalpha('ab12', -4) = 2
#> [1] 2
```
