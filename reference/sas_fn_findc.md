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
`sas_fn_find()`, `sas_fn_findw()`, `sas_fn_first()`, `sas_fn_ifc()`,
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
# FINDC: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# FINDC returns the position of the first character that is in the list 'cb':
# 'b' at position 2.
sas_fn_findc("abc", "cb") # findc('abc', 'cb') = 2
#> [1] 2

# No character of the list occurs, so the result is 0.
sas_fn_findc("abc", "x") # findc('abc', 'x') = 0
#> [1] 0

# Modifier i ignores case, so 'B' matches 'b' at position 2.
sas_fn_findc("abc", "B", "i") # findc('abc', 'B', 'i') = 2
#> [1] 2

# Modifier k searches for characters NOT in the list; the first character other
# than 'a' is at position 2.
sas_fn_findc("abc", "a", "k") # findc('abc', 'a', 'k') = 2
#> [1] 2

# Modifier d adds the digits to the (blank) character list, so the digit '1' at
# position 3 is found.
sas_fn_findc("ab1", " ", "d") # findc('ab1', '', 'd') = 3
#> [1] 3
```
