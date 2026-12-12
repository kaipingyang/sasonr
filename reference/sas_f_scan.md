# SAS `SCAN(string, count <, character-list <, modifiers>>)`

The n-th word. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format. Words are extracted from it.

  - n:
    
    Nonzero integer word number. A positive value counts words from the
    left, a negative value from the right (-1 is the last word); 0 or
    missing gives a blank result with a note in the log.

  - dlm:
    
    Optional character list of delimiters, each character a separate
    delimiter. Default: blank \! $ percent-sign & ( ) \* + , - . / ; \<
    ^ |.

  - mods:
    
    Optional modifier string. m makes every delimiter separate words, so
    adjacent delimiters enclose an empty word; q ignores delimiters
    inside quoted substrings; b counts words from the end; i ignores
    case; k makes the delimiters all characters NOT listed; a, d, l, u,
    s, p, n, f, x, c, h add letters, digits, lowercase, uppercase,
    whitespace, punctuation, name characters, name-start characters,
    hexadecimal digits, control characters or tabs to the delimiters.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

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
`sas_f_repeat()`, `sas_f_reverse()`, `sas_f_right()`, `sas_f_strip()`,
`sas_f_substr()`, `sas_f_substrn()`, `sas_f_translate()`,
`sas_f_transtrn()`, `sas_f_tranwrd()`, `sas_f_trim()`, `sas_f_trimn()`,
`sas_f_upcase()`, `sas_f_verify()`, `sas_f_whichc()`

## Examples

``` r
# SCAN: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# The first word (default delimiters include the blank).
sas_f_scan("a b c", 1) # scan('a b c',1) = "a"
#> [1] "a"

# A negative count counts words from the end: -1 is the last word.
sas_f_scan("a b c", -1) # scan('a b c',-1) = "c"
#> [1] "c"

# A count beyond the number of words gives a blank.
sas_f_scan("a b c", 4) # scan('a b c',4) = ""
#> [1] ""

# Consecutive delimiters count as one, so the third word is 'c'.
sas_f_scan("a,b,,c", 3) # scan('a,b,,c',3) = "c"
#> [1] "c"
```
