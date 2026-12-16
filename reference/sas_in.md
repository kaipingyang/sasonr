# SAS IN and BETWEEN-AND operators

`sas_in(x, set)` is the SAS operator `x in (...)`: 1 where `x` equals
one of the values of `set`, 0 elsewhere. Values compare as `sas_eq()`
compares them (trailing blanks do not count, missing values of the same
kind are equal). `colon = TRUE` is `IN:`, which compares prefixes: `x
in: ('A', 'B')` is `(x =: 'A') or (x =: 'B')`.

## Usage

``` r
sas_in(x, set, colon = FALSE)

sas_between(x, lo, hi)
```

## Arguments

  - x:
    
    A character or numeric vector.

  - set:
    
    The values of the list: a vector or a list of values of the type of
    `x`.

  - colon:
    
    `TRUE` for `IN:` (character values only).

  - lo, hi:
    
    The bounds, of the type of `x`; recycled.

## Value

A numeric vector of 1 and 0.

## Details

`sas_between(x, lo, hi)` is `x between lo and hi`: 1 where `x` lies in
the range from the smaller bound to the larger one, bounds included, so
the bounds may come in either order. Missing values sort lowest, as in
`sas_lt()`.

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_cumsum()`, `sas_eq()`, `sas_first()`,
`sas_fn_lag()`, `sas_if_else()`, `sas_retain()`, `sas_true()`

## Examples

``` r
sas_in(c("A  ", "C"), c("A", "B"))
#> [1] 1 0
# 1 0
# IN: compares prefixes
sas_in(c("AB1", "C"), c("AB", "X"), colon = TRUE)
#> [1] 1 0
# 1 0
# missing values sort lowest; the bounds may come in either order
sas_between(c(NA, 2, 5), 3, 1)
#> [1] 0 1 0
# 0 1 0
```
