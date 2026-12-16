# SAS concatenation, MIN and MAX operators

`sas_concat(x, y)` is the SAS operator `x || y`: the values joined as
they are, trailing blanks included. A number is first written with the
format BEST12., right-aligned in 12 characters (the documented
conversion). A character `NA` is the blank value `" "`:
`sas_concat(NA_character_, "a")` is `" a"`.

## Usage

``` r
sas_concat(x, y)

sas_max_op(x, y)

sas_min_op(x, y)
```

## Arguments

  - x, y:
    
    Two character vectors or two numeric vectors (`sas_concat()` also
    takes numbers); a value of length 1 is recycled.

## Value

`sas_concat()`: a character vector. `sas_max_op()` and `sas_min_op()`: a
vector of the type of `x`.

## Details

There is no infix form: sasonr's `||` binds more loosely than arithmetic
(`a || b + 1` is `a || (b + 1)`), while an R operator `%...%` binds more
tightly than `+`, which would silently change results.

`sas_max_op(x, y)` and `sas_min_op(x, y)` are the operators `<>` (MAX)
and `><` (MIN). Unlike the functions MAX and MIN, they do not skip
missing values: a missing value is smaller than every number, so `.
>< 1` is `.` and `. <> 1` is 1. Character values compare as `sas_eq()`
compares them.

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_cumsum()`, `sas_eq()`, `sas_first()`, `sas_fn_lag()`,
`sas_if_else()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
sas_concat("AB  ", "C")
#> [1] "AB  C"
# "AB  C"
sas_concat("n=", 5)
#> [1] "n=           5"
# "n=           5"
sas_min_op(c(NA, 3), 1)
#> [1] NA  1
# NA 1
sas_max_op(c(NA, 3), 1)
#> [1] 1 3
# 1 3
```
