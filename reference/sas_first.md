# FIRST. and LAST. flags of BY groups

`sas_first(a, b)` is the SAS variable `FIRST.b` of a step with `BY a
b;`: 1 on the first row of each BY group of `b`, 0 elsewhere.
`sas_last()` is `LAST.b`: 1 on the last row of each group. Pass the BY
variables up to the one whose flag you want, in BY order: a group of `b`
also starts where `a` changes.

## Usage

``` r
sas_first(...)

sas_last(...)
```

## Arguments

  - ...:
    
    The BY variables, numeric or character vectors of one length.

## Value

A numeric vector of 1 and 0.

## Details

Values compare as `sas_eq()` compares them: trailing blanks do not
count, special missing values form groups of their own. The rows are
taken in the order given (BY groups are consecutive rows, as after PROC
SORT or with `BY NOTSORTED`).

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_cumsum()`, `sas_eq()`, `sas_fn_lag()`,
`sas_if_else()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
g <- c("a", "a ", "b")
sas_first(g)
#> [1] 1 0 1
# 1 0 1
sas_last(g)
#> [1] 0 1 1
# 0 1 1
# FIRST.v of BY g v
sas_first(c(1, 1, 2), c(5, 6, 6))
#> [1] 1 1 1
# 1 1 1
```
