# SAS `CAT(item-1 <, ..., item-n>)`

Concatenates without removing blanks. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Character or numeric items to concatenate. Numeric items are
    converted with the BESTw. format and leading blanks are removed; a
    missing number becomes `.`. Character items are used as is, with all
    leading and trailing blanks kept.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

  - .len:
    
    Internal: length of the result buffer (the length of the target
    variable).

  - .self:
    
    Internal: `TRUE` when the target variable is also one of the items.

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
`sas_fn_byte()`, `sas_fn_cats()`, `sas_fn_catt()`, `sas_fn_catx()`,
`sas_fn_char()`, `sas_fn_choosec()`, `sas_fn_coalescec()`,
`sas_fn_collate()`, `sas_fn_compare()`, `sas_fn_compbl()`,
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
# CAT: each call is explained above it and followed by its result

# CAT concatenates without removing blanks, so the blanks around ' b ' are kept
# (trailing blanks of the result are not shown).
sas_fn_cat("a", " b ", "c ") # cat('a', ' b ', 'c ') = "a b c"
#> [1] "a b c "

# A numeric argument is converted with the BEST12. format and its leading
# blanks are removed, giving 'x1'.
sas_fn_cat("x", 1) # cat('x', 1) = "x1"
#> [1] "x1"

# The literal '' is one blank character in SAS, and CAT keeps it, so the result
# is 'a b'.
sas_fn_cat("a", " ", "b") # cat('a', '', 'b') = "a b"
#> [1] "a b"

# A missing numeric argument is converted to the character '.', giving 'a.b'.
sas_fn_cat("a", NA_real_, "b") # cat('a', ., 'b') = "a.b"
#> [1] "a.b"
```
