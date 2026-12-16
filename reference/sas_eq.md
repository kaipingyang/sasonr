# SAS comparison operators

`sas_eq(x, y)` is the SAS comparison `x = y`; `sas_ne()`, `sas_lt()`,
`sas_le()`, `sas_gt()` and `sas_ge()` are `^=`, `<`, `<=`, `>` and `>=`.
They compare by the documented rules of the SAS language:

## Usage

``` r
sas_eq(x, y, colon = FALSE)

sas_ne(x, y, colon = FALSE)

sas_lt(x, y, colon = FALSE)

sas_le(x, y, colon = FALSE)

sas_gt(x, y, colon = FALSE)

sas_ge(x, y, colon = FALSE)
```

## Arguments

  - x, y:
    
    Two character vectors or two numeric vectors; a value of length 1 is
    recycled. A logical vector counts as numeric (`NA` is the missing
    value).

  - colon:
    
    `TRUE` for the colon modifier.

## Value

A numeric vector of 1 and 0.

## Details

  - A missing value is smaller than every number. The special missing
    values sort in their documented order: `._` first, then `.`, then
    `.A` to `.Z`.

  - A missing value equals a missing value of the same kind: `.` equals
    `.`, `.A` equals `.A`, and `.A` does not equal `.`.

  - A number below the smallest normal number (about `2.2e-308`)
    compares as 0 with any other number. Two such numbers compared with
    each other are not supported.

  - Character values are compared without their trailing blanks, so `"AB
    "` equals `"AB"`. A character variable holds its value padded with
    blanks to its length. Characters are ordered by their bytes.

  - The result is the number 1 (true) or 0 (false), never missing, as in
    a SAS program. Use `sas_true()` to get `TRUE`/`FALSE` for `filter()`
    or `if_else()`.

  - A character `NA` is the blank value `" "` (a sasonr character value
    is never missing): `sas_eq(NA_character_, " ")` is 1.

Do not subset with the result directly: `df[sas_eq(df$x, "A"), ]`
indexes the rows by the numbers 1 and 0 (row 1 for every match, no row
for the others), not by a condition. Write `df[sas_true(sas_eq(df$x,
"A")), ]` or `dplyr::filter(df, sas_true(sas_eq(x, "A")))`.

`colon = TRUE` is the colon modifier (`=:`, `<:` ...): both values are
cut to the length of the shorter one before the comparison, so
`sas_eq(x, "AB", colon = TRUE)` is true for every value that starts with
`"AB"`. Lengths count bytes. It compares character values only.

A character value compared with a numeric value fails (in a SAS program
one of them is converted, with a NOTE; write the conversion in R).

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_cumsum()`, `sas_first()`, `sas_fn_lag()`,
`sas_if_else()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
# trailing blanks do not count
sas_eq("AB  ", "AB")
#> [1] 1
# 1
# a missing value is smaller than every number
sas_lt(NA, -1e300)
#> [1] 1
# 1
# a missing value equals a missing value of the same kind
sas_eq(c(NA, 1), NA)
#> [1] 1 0
# 1 0
sas_eq(sas_missing(".A"), NA)
#> [1] 0
# 0
# the colon modifier: compare the prefixes
sas_eq(c("ABC", "AXC"), "AB", colon = TRUE)
#> [1] 1 0
# 1 0
# keep the rows where a padded value equals "AB"
df <- data.frame(x = c("AB  ", "CD  "))
dplyr::filter(df, sas_true(sas_eq(x, "AB")))
#>      x
#> 1 AB  
```
