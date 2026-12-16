# SAS functions

``` r
library(sasonr)
```

Every SAS function that sasonr implements is an R function named
`sas_fn_<name>()`. `SCAN()` is `sas_fn_scan()`, `INTNX()` is
`sas_fn_intnx()`. Translated code calls the same functions, so a call
from R gives the same value as the function inside a DATA step.

The arguments come in the SAS order. The functions are vectorised: every
argument may be a vector.

## The categories

| category                         | examples                                                                                     |
| -------------------------------- | -------------------------------------------------------------------------------------------- |
| character                        | `sas_fn_scan()`, `sas_fn_substr()`, `sas_fn_catx()`, `sas_fn_tranwrd()`, `sas_fn_compress()` |
| numeric, truncation and rounding | `sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_int()`, `sas_fn_mod()`                          |
| descriptive statistics           | `sas_fn_sum()`, `sas_fn_mean()`, `sas_fn_n()`, `sas_fn_nmiss()`                              |
| probability and distributions    | `sas_fn_probnorm()`, `sas_fn_cdf()`, `sas_fn_quantile()`                                     |
| date and time                    | `sas_fn_mdy()`, `sas_fn_intnx()`, `sas_fn_intck()`, `sas_fn_yrdif()`                         |
| special                          | `sas_fn_prxmatch()`, `sas_fn_band()`, `sas_fn_missing()`, `sas_fn_prxchange()`               |
| formats and informats            | `sas_fn_putn()`, `sas_fn_inputn()`                                                           |
| macro and files                  | `sas_fn_symget()`, `sas_fn_exist()`                                                          |

The [Reference](https://kaipingyang.github.io/sasonr/reference/index.md)
lists every function by category. Each reference page gives the SAS
syntax, the differences from base R and examples.

## Missing values

A numeric missing value is `NA`. A special missing value such as `.A`
comes from `sas_missing()`. A character missing value is a blank string.

The functions treat missing values as documented for SAS 9.4:

``` r
# SUM ignores missing values
sas_fn_sum(1, NA_real_, 3)
#> [1] 4
# 4
# all arguments missing: the result is missing
sas_fn_sum(NA_real_, NA_real_)
#> [1] NA
# NA
# 30 February is not a date: the result is missing, with a NOTE
sas_fn_mdy(2, 30, 2024)
#> Warning: NOTE: Invalid argument to function MDY(2,30,2024).
#> [1] NA
# NA
```

## Examples by category

``` r
# character: a negative count counts words from the end
sas_fn_scan("a b c", -1)
#> [1] "c"
# "c"
# character: a blank item is skipped
sas_fn_catx("-", "a", " ", "c")
#> [1] "a-c"
# "a-c"
# rounding: halves go away from zero
sas_fn_round(-2.5)
#> [1] -3
# -3
# rounding: 2.45 is taken as the exact decimal, so 2.5 (base R gives 2.4)
sas_fn_round(2.45, 0.1)
#> [1] 2.5
# 2.5
# dates are day counts from 1 January 1960: 15 March 2024 is 23450
sas_fn_mdy(3, 15, 2024)
#> [1] 23450
# 23450
# the end of the next month
sas_fn_intnx("month", 21929, 1, "e")
#> [1] 21974
# 21974
```

## Functions in a DATA step

The [functions
guide](https://kaipingyang.github.io/sasonr/articles/guide-functions.md)
shows the same functions inside a SAS program given to `sas_run()`, and
how rounding works.
