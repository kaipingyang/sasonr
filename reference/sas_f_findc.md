# SAS `FINDC(string <, characters> <, modifiers> <, start>)`

Position of a character from a list. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format. This is the string searched.

  - chars:
    
    Character string; each character is a separate item of the list
    (order does not matter). Default blank (no characters, so only
    modifier classes are used).

  - a3:
    
    Either the modifiers (if character) or the start position (if
    numeric); the two may be given in either order. Modifiers: i ignores
    case; k (or v) searches for characters NOT in the list; b searches
    from right to left; t trims trailing blanks; o processes modifiers
    and characters only once; a, d, l, u, s, p, n, f, x, c, h add
    letters, digits, lowercase, uppercase, whitespace, punctuation, name
    characters, name-start characters, hexadecimal digits, control
    characters or tabs to the list. Start: a positive value searches
    rightwards from that position, a negative value searches leftwards
    from position |start|.

  - a4:
    
    Either the modifiers (if character) or the start position (if
    numeric); the two may be given in either order. Modifiers: i ignores
    case; k (or v) searches for characters NOT in the list; b searches
    from right to left; t trims trailing blanks; o processes modifiers
    and characters only once; a, d, l, u, s, p, n, f, x, c, h add
    letters, digits, lowercase, uppercase, whitespace, punctuation, name
    characters, name-start characters, hexadecimal digits, control
    characters or tabs to the list. Start: a positive value searches
    rightwards from that position, a negative value searches leftwards
    from position |start|.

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
`sas_f_dequote()`, `sas_f_find()`, `sas_f_findw()`, `sas_f_first()`,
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
# FINDC: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# FINDC returns the position of the first character that is in the list 'cb':
# 'b' at position 2.
sas_f_findc("abc", "cb") # findc('abc', 'cb') = 2
#> [1] 2

# No character of the list occurs, so the result is 0.
sas_f_findc("abc", "x") # findc('abc', 'x') = 0
#> [1] 0

# Modifier i ignores case, so 'B' matches 'b' at position 2.
sas_f_findc("abc", "B", "i") # findc('abc', 'B', 'i') = 2
#> [1] 2

# Modifier k searches for characters NOT in the list; the first character other
# than 'a' is at position 2.
sas_f_findc("abc", "a", "k") # findc('abc', 'a', 'k') = 2
#> [1] 2

# Modifier d adds the digits to the (blank) character list, so the digit '1' at
# position 3 is found.
sas_f_findc("ab1", " ", "d") # findc('ab1', '', 'd') = 3
#> [1] 3
```
