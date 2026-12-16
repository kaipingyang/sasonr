# SAS `FINDW(string, word <, delimiters> <, modifiers> <, start>)`

Position (or number) of a word. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format. This is the string searched.

  - word:
    
    Character word to find; leading and trailing blanks are ignored. It
    must be delimited on both sides by delimiters or the string ends.

  - dlm:
    
    Optional delimiter characters. Default: blank \! $ percent-sign & (
    ) \* + , - . / ; \< ^ |.

  - a4:
    
    Either the modifiers (if character) or the start position (if
    numeric). Modifiers: i ignores case; e returns the word number
    instead of the character position; t trims trailing blanks; a, d, l,
    u, s, p, n, f, x, c, h add the matching character classes to the
    delimiters; k makes the delimiters the characters NOT listed.
    Default blank (no modifiers). If numeric, it is the start position
    (see `a5`).

  - a5:
    
    Start position (numeric), used when `a4` holds modifiers. A positive
    value searches rightwards from that position; a negative value
    searches leftwards from position |start|. Default 1.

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
`sas_fn_countc()`, `sas_fn_countw()`, `sas_fn_dequote()`,
`sas_fn_find()`, `sas_fn_findc()`, `sas_fn_first()`, `sas_fn_ifc()`,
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
# FINDW: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# FINDW returns the position of the word 'cat', delimited by blanks: 5.
sas_fn_findw("the cat sat", "cat") # findw('the cat sat', 'cat') = 5
#> [1] 5

# 'at' occurs only inside other words, never as a whole word, so the result is
# 0.
sas_fn_findw("the cat sat", "at") # findw('the cat sat', 'at') = 0
#> [1] 0

# With ',' as the delimiter, the word 'b' starts at position 3.
sas_fn_findw("a,b,c", "b", ",") # findw('a,b,c', 'b', ',') = 3
#> [1] 3

# Modifier i ignores case, so 'cat' matches 'Cat' at position 5.
sas_fn_findw("The Cat", "cat", " ", "i") # findw('The Cat', 'cat', ' ', 'i') = 5
#> [1] 5

# Modifier e returns the word number instead of the character position: 'sat'
# is the 3rd word.
sas_fn_findw("the cat sat", "sat", " ", "e") # findw('the cat sat', 'sat', ' ', 'e') = 3
#> [1] 3
```
