# SAS `CATX(delimiter, item-1 <, ..., item-n>)`

Strips items and joins the non-blank ones with a delimiter. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - sep:
    
    Delimiter string inserted between consecutive nonblank items, used
    as given (its blanks are kept).

  - ...:
    
    Character or numeric items to concatenate. Numeric items are
    converted with the BESTw. format and leading blanks are removed; a
    missing number becomes `.`. Leading and trailing blanks are removed
    from every item, and blank or missing items are skipped together
    with their delimiter.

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
`sas_fn_byte()`, `sas_fn_cat()`, `sas_fn_cats()`, `sas_fn_catt()`,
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
# CATX: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# Join the items with the delimiter '-'.
sas_fn_catx("-", "a", "b", "c") # catx('-','a','b','c') = "a-b-c"
#> [1] "a-b-c"

# Leading and trailing blanks of every item are removed before joining.
sas_fn_catx("-", "  a ", "b  ", " c") # catx('-','  a ','b  ',' c') = "a-b-c"
#> [1] "a-b-c"

# A blank item is skipped (no doubled delimiter).
sas_fn_catx("-", "a", " ", "c") # catx('-','a',' ','c') = "a-c"
#> [1] "a-c"

# A numeric missing item is not skipped: it is written as '.'.
sas_fn_catx("-", "a", NA_real_, "c") # catx('-','a',.,'c') = "a-.-c"
#> [1] "a-.-c"
```
