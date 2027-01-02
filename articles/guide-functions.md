# Functions, formats and rounding

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

sasonr implements SAS functions, formats and informats in R with SAS 9.4
semantics for:

  - missing values;
  - fixed-length character results and result lengths;
  - `_ERROR_` diagnostics.

Every function has a reference page (see
[Reference](https://kaipingyang.github.io/sasonr.functions/reference/index.html))
with the SAS syntax and the differences from base R.

## Calling SAS functions inside a DATA step

``` r
res <- sas_run(
  "
data _null_;
  s = 'a,b,,c';
  w2 = scan(s, 2, ',');
  wl = scan(s, -1, ',');
  c  = compress('A-1 B-2', '-', 's');
  x  = catx('/', 'a', ' ', 'b');
  d  = intnx('month', '15MAR2026'd, 1, 'e');
  put w2= wl= c= x= d= date9.;
run;
"
)
sas_log(res)
#> 1          
#> 2          data _null_;
#> 3            s = 'a,b,,c';
#> 4            w2 = scan(s, 2, ',');
#> 5            wl = scan(s, -1, ',');
#> 6            c  = compress('A-1 B-2', '-', 's');
#> 7            x  = catx('/', 'a', ' ', 'b');
#> 8            d  = intnx('month', '15MAR2026'd, 1, 'e');
#> 9            put w2= wl= c= x= d= date9.;
#> 10         run;
#> 
#> w2=b wl=c c=A1B2 x=a/b d=30APR2026
```

## Calling them from R

The implementations are exported as `sas_fn_<name>()`, so translated
code can run on its own and you can use them directly:

``` r
sas_fn_round(2.675, 0.01)
#> [1] 2.68
sas_fn_scan("a b c", 2)
#> [1] "b"
```

## Missing values from R

sasonr has two kinds of missing value:

| R value         | SAS value                     | in a `sas_fn_*()` call                                                                                           |
| --------------- | ----------------------------- | ---------------------------------------------------------------------------------------------------------------- |
| `NA_real_`      | the numeric missing value `.` | a missing argument                                                                                               |
| `NA` (logical)  | depends on the argument       | blank in a character argument, `.` in a numeric one; where either type fits, the result both give, else an error |
| `NA_character_` | the blank value `' '`         | a blank argument                                                                                                 |

A character value is never missing in sasonr: it is blank. So a
character `NA` gives the same result as `" "`, element by element:

``` r
sas_fn_upcase(c("a", NA))
#> [1] "A" " "
sas_fn_cats(c("a", NA), "b")
#> [1] "ab" "b"
sas_fn_length(NA_character_)
#> [1] 1
sas_fn_missing(NA_character_)
#> [1] 1
sas_fn_index(NA_character_, "a")
#> [1] 0
```

The empty string `""` is not the same as `NA`. It is a value of length
zero, the kind of value that `TRIMN` returns:

``` r
sas_fn_lengthc(c(NA, " ", ""))
#> [1] 1 1 0
```

## Rounding

The SAS rounding rules that sasonr implements differ from base R in ways
that matter for clinical tables:

| Situation                                              | sasonr                                              | base R                            |
| ------------------------------------------------------ | --------------------------------------------------- | --------------------------------- |
| `ROUND(x, unit)` on halves                             | away from zero                                      | half to even (`round(0.5) == 0`)  |
| values just below a half in binary (e.g. 1.005, 2.675) | rounded up: `ROUND` applies a small relative fuzz   | rounded down                      |
| `w.d` formats                                          | rounding with a much smaller tolerance than `ROUND` | `sprintf()` uses the binary value |
| negative values that round to zero                     | `ROUND` then `put` shows `0.00`                     | `-0.00` is possible               |

``` r
x <- c(1.005, 2.675, 23 / 80 * 100)
round(x, c(2, 2, 1)) # base R
#> [1]  1.00  2.67 28.70
sas_fn_round(x, c(0.01, 0.01, 0.1)) # SAS ROUND
#> [1]  1.01  2.68 28.80
```

Some values stop with `sasonr_unsupported` instead of returning a value
that may be wrong: values for which sasonr cannot determine the result
exactly, such as a few edge windows of the fuzz and very narrow `BEST`
widths.
