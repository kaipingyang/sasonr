# SAS logical operators and truth values

`sas_true(x)` is the truth value of a SAS expression, as an IF statement
sees it: a missing value and 0 are false, every other number is true. It
returns `TRUE`/`FALSE`, for `filter()`, `if_else()` or `if`.

## Usage

``` r
sas_true(x)

sas_not(x)

sas_and(x, y)

sas_or(x, y)
```

## Arguments

  - x, y:
    
    Numeric vectors (a logical vector is taken as it is: `NA` is false);
    a value of length 1 is recycled.

## Value

`sas_true()`: a logical vector without `NA`. The operators: a numeric
vector of 1 and 0.

## Details

`sas_and(x, y)`, `sas_or(x, y)` and `sas_not(x)` are the operators `AND`
(`&`), `OR` (`|`) and `NOT` (`^`). They take truth values as
`sas_true()` does and give the number 1 or 0, never missing: `. and 1`
is 0, `not .` is 1. Both operands are evaluated. Like the comparisons,
they give numbers: subset rows with `sas_true(sas_and(x, y))`, not with
the 1/0 result itself.

A character value used as a condition fails (in a SAS program it is
converted to a number, with a NOTE).

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_cumsum()`, `sas_eq()`, `sas_first()`,
`sas_fn_lag()`, `sas_if_else()`, `sas_in()`, `sas_retain()`

## Examples

``` r
# a missing value and 0 are false
sas_true(c(1, 0, NA, -2))
#> [1]  TRUE FALSE FALSE  TRUE
# TRUE FALSE FALSE TRUE
sas_and(c(1, NA), 1)
#> [1] 1 0
# 1 0
sas_or(NA, 0)
#> [1] 0
# 0
sas_not(c(0, NA, 3))
#> [1] 1 1 0
# 1 1 0
```
