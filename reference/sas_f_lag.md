# LAG and DIF over a whole vector

`sas_f_lag(x, n)` is the SAS function LAGn called on every row: the
value of `x` from `n` rows earlier, missing (the blank value " " for
character values) on the first `n` rows. `sas_f_dif(x, n)` is DIFn, `x`
minus its LAGn: missing where either is missing (a special missing value
gives `.`). A difference too large for a number gives a missing value
and is a data error ("A number has become too large").

## Usage

``` r
sas_f_lag(x, n = 1L, length = NULL)

sas_f_dif(x, n = 1L)
```

## Arguments

  - x:
    
    A numeric vector (`sas_f_lag()` also takes character vectors).

  - n:
    
    The lag: a whole number from 1 (LAG, LAG1) up.

  - length:
    
    For character values: their length in bytes. The first `n` results
    are blanks of this length (one blank when `NULL`).

## Value

A vector of the type of `x`, as long as `x`.

## Details

In a SAS program LAG keeps one queue per call, which moves only when the
call runs: `if c then y = lag(x);` is not `lag()` of the rows where `c`
is true. These functions are the unconditional calls, over all rows; the
DATA steps of `sas_run()` keep the queue of each call themselves.

A character `NA` in `x` counts as the blank value `" "` (SAS has no
character missing value apart from blank). A logical `NA` fails loud for
`sas_f_lag()` (it may be a number or a text) and is the numeric missing
value for `sas_f_dif()`.

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_by_first()`, `sas_concat()`, `sas_cumsum()`, `sas_eq()`,
`sas_in()`, `sas_true()`

## Examples

``` r
sas_f_lag(c(1, 2, 3))
#> [1] NA  1  2
# NA 1 2
sas_f_lag(c("a", "b"))
#> [1] " " "a"
# " " "a"
sas_f_lag(c("abc", "de "), length = 3)
#> [1] "   " "abc"
# "   " "abc"
sas_f_dif(c(1, 4, 9, NA, 25))
#> [1] NA  3  5 NA NA
# NA 3 5 NA NA
```
