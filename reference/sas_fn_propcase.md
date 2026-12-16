# SAS `PROPCASE(argument <, delimiters>)`

Converts to proper case. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Character string. A numeric value is first converted to character
    with the BEST12. format. The first letter of each word is uppercased
    and all other letters lowercased.

  - dlm:
    
    Optional characters that start a new word, replacing the default
    set: blank, slash, hyphen, open parenthesis, period and tab. Other
    characters do not start a word: `"o'brien"` gives `"O'brien"`,
    `"a.b,c;d"` gives `"A.B,c;d"`, and `"a(b"` gives `"A(B"` while
    `"a)b"` gives `"A)b"`.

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

## Letters outside ASCII

Letters outside ASCII get the upper or lower case of a UTF-8 session (e
with acute accent becomes E with acute accent). In an R session that is
not UTF-8, and for a letter whose other case has a different number of
bytes, the function fails loud.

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
`sas_fn_klength()`, `sas_fn_ksubstr()`, `sas_fn_left()`,
`sas_fn_length()`, `sas_fn_lengthc()`, `sas_fn_lengthm()`,
`sas_fn_lengthn()`, `sas_fn_lowcase()`, `sas_fn_notalnum()`,
`sas_fn_notalpha()`, `sas_fn_notdigit()`, `sas_fn_notlower()`,
`sas_fn_notprint()`, `sas_fn_notpunct()`, `sas_fn_notspace()`,
`sas_fn_notupper()`, `sas_fn_quote()`, `sas_fn_rank()`,
`sas_fn_repeat()`, `sas_fn_reverse()`, `sas_fn_right()`,
`sas_fn_scan()`, `sas_fn_strip()`, `sas_fn_substr()`,
`sas_fn_substrn()`, `sas_fn_translate()`, `sas_fn_transtrn()`,
`sas_fn_tranwrd()`, `sas_fn_trim()`, `sas_fn_trimn()`,
`sas_fn_upcase()`, `sas_fn_verify()`, `sas_fn_whichc()`

## Examples

``` r
# PROPCASE: each call is explained above it and followed by its result

# PROPCASE capitalizes the first letter of each word and lowercases the other
# letters.
sas_fn_propcase("hello WORLD") # propcase('hello WORLD') = "Hello World"
#> [1] "Hello World"

# The second argument replaces the default delimiters: with only '-' the blank
# no longer starts a word, so 'c' stays lowercase.
sas_fn_propcase("a-b c", "-") # propcase('a-b c', '-') = "A-B c"
#> [1] "A-B c"

# With the default delimiters (blank, slash, hyphen, open parenthesis, period,
# tab) the letter after '-' is capitalized.
sas_fn_propcase("jean-luc") # propcase('jean-luc') = "Jean-Luc"
#> [1] "Jean-Luc"

# A blank string stays blank.
sas_fn_propcase(" ") # propcase('') = ""
#> [1] " "
```
