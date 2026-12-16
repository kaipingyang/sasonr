# LAG and DIF over a whole vector

`sas_fn_lag(x, n)` is the SAS function LAGn called on every row: the
value of `x` from `n` rows earlier, missing (the blank value " " for
character values) on the first `n` rows. `sas_fn_dif(x, n)` is DIFn, `x`
minus its LAGn: missing where either is missing (a special missing value
gives `.`). A difference too large for a number gives a missing value
and is a data error ("A number has become too large").

## Usage

``` r
sas_fn_lag(x, n = 1L, length = NULL, .when = NULL)

sas_fn_dif(x, n = 1L, .when = NULL)
```

## Arguments

  - x:
    
    A numeric vector (`sas_fn_lag()` also takes character vectors).

  - n:
    
    The lag: a whole number from 1 (LAG, LAG1) up.

  - length:
    
    For character values: their length in bytes. The first `n` results
    are blanks of this length (one blank when `NULL`).

  - .when:
    
    `NULL` (the call runs on every row) or a logical vector, one value
    per row: the rows where the call runs (only `TRUE` counts).

## Value

A vector of the type of `x`, as long as `x` (or as `.when`).

## Details

In a SAS program LAG keeps one queue per call, which moves only when the
call runs: `if c then y = lag(x);` is not `lag()` of the rows where `c`
is true. Without `.when` these functions are the unconditional calls,
over all rows. With `.when` they are a call that runs only on the rows
where `.when` is `TRUE`: the queue takes the values of those rows only,
and the result on such a row is the value of the `n`-th earlier row
where the call ran (or missing). On the other rows the result is `x`
itself; use it only on the rows where the call runs.

A character `NA` in `x` counts as the blank value `" "` (sasonr has no
character missing value apart from blank). A logical `NA` fails loud for
`sas_fn_lag()` (it may be a number or a text) and is the numeric missing
value for `sas_fn_dif()`.

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_cumsum()`, `sas_eq()`, `sas_first()`,
`sas_if_else()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
sas_fn_lag(c(1, 2, 3))
#> [1] NA  1  2
# NA 1 2
sas_fn_lag(c("a", "b"))
#> [1] " " "a"
# " " "a"
sas_fn_lag(c("abc", "de "), length = 3)
#> [1] "   " "abc"
# "   " "abc"
sas_fn_dif(c(1, 4, 9, NA, 25))
#> [1] NA  3  5 NA NA
# NA 3 5 NA NA
# if x > 1 then y = lag(x);  (y is used only where x > 1)
x <- c(1, 2, 0, 3)
sas_fn_lag(x, .when = x > 1)
#> [1]  1 NA  0  2
# 1 NA 0 2
```
