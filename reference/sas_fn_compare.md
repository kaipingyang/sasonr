# SAS `COMPARE(string-1, string-2 <, modifiers>)`

Position of the first difference (signed). See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - a:
    
    First character string (SAS string-1).

  - b:
    
    Second character string (SAS string-2); the shorter string is padded
    with blanks.

  - mods:
    
    Optional modifier string, default none. i ignores case; l removes
    leading blanks before comparing; n treats both strings as SAS name
    literals (quotes and n removed, case ignored); : truncates the
    longer string to the length of the shorter one.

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
`sas_fn_coalescec()`, `sas_fn_collate()`, `sas_fn_compbl()`,
`sas_fn_compress()`, `sas_fn_count()`, `sas_fn_countc()`,
`sas_fn_countw()`, `sas_fn_dequote()`, `sas_fn_find()`,
`sas_fn_findc()`, `sas_fn_findw()`, `sas_fn_first()`, `sas_fn_ifc()`,
`sas_fn_index()`, `sas_fn_indexc()`, `sas_fn_indexw()`,
`sas_fn_klength()`, `sas_fn_ksubstr()`, `sas_fn_left()`,
`sas_fn_length()`, `sas_fn_lengthc()`, `sas_fn_lengthm()`,
`sas_fn_lengthn()`, `sas_fn_lowcase()`, `sas_fn_notalnum()`,
`sas_fn_notalpha()`, `sas_fn_notdigit()`, `sas_fn_notlower()`,
`sas_fn_notprint()`, `sas_fn_notpunct()`, `sas_fn_notspace()`,
`sas_fn_notupper()`, `sas_fn_propcase()`, `sas_fn_quote()`,
`sas_fn_rank()`, `sas_fn_repeat()`, `sas_fn_reverse()`,
`sas_fn_right()`, `sas_fn_scan()`, `sas_fn_strip()`, `sas_fn_substr()`,
`sas_fn_substrn()`, `sas_fn_translate()`, `sas_fn_transtrn()`,
`sas_fn_tranwrd()`, `sas_fn_trim()`, `sas_fn_trimn()`,
`sas_fn_upcase()`, `sas_fn_verify()`, `sas_fn_whichc()`

## Examples

``` r
# COMPARE: each call is explained above it and followed by its result

# COMPARE returns 0 when the two strings are equal.
sas_fn_compare("abc", "abc") # compare('abc', 'abc') = 0
#> [1] 0

# The strings first differ at position 3; the sign is negative because 'c'
# sorts before 'd', so -3.
sas_fn_compare("abc", "abd") # compare('abc', 'abd') = -3
#> [1] -3

# The first difference is at position 3 and 'd' sorts after 'c', so the result
# is +3.
sas_fn_compare("abd", "abc") # compare('abd', 'abc') = 3
#> [1] 3

# Modifier i ignores case, so 'ABC' and 'abc' compare equal (0).
sas_fn_compare("ABC", "abc", "i") # compare('ABC', 'abc', 'i') = 0
#> [1] 0

# The shorter string is padded with blanks; 'c' sorts after a blank, so the
# result is +3 (first difference at 3).
sas_fn_compare("abc", "ab") # compare('abc', 'ab') = 3
#> [1] 3

# Modifier : truncates the longer string to the length of the shorter one, so
# 'ab' and 'abc' compare equal.
sas_fn_compare("ab", "abc", ":") # compare('ab', 'abc', ':') = 0
#> [1] 0
```
