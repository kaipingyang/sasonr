# The SAS language in R code

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

The operator, value, IF-THEN/ELSE, BY-group, RETAIN and LAG functions
are in [The SAS language in R
code](https://kaipingyang.github.io/sasonr.functions/articles/family-language.html)
on the sasonr.functions site. This page keeps the parts that need the
core session or the translator.

## SAS expressions as text

`sas_expr()` takes a SAS expression as text. It works inside `filter()`
and `mutate()` and in the `where =` argument of a procedure.

``` r
a <- data.frame(x = c(1, NA, 3), y = c("a", "b", "a"))
# rows where x < 2 (a missing x is less than 2)
a |> dplyr::filter(sas_expr("x < 2"))
#>    x y
#> 1  1 a
#> 2 NA b
# 1 where y = 'a', else 0
a |> dplyr::mutate(is_a = sas_expr("y = 'a'"))
#>    x y is_a
#> 1  1 a    1
#> 2 NA b    0
#> 3  3 a    1
```

## Variable attributes and macro variables in a DATA step

Two groups of helpers belong to the procedure form of the DATA step. Use
them in the function you give to `sas_data_step()`.

| SAS                                               | R                                                                         |
| ------------------------------------------------- | ------------------------------------------------------------------------- |
| `LENGTH`, `FORMAT`, `INFORMAT`, `LABEL`, `ATTRIB` | `sas_attrs(v = sas_char(), w = sas_num())` in `sas_data_output(attrs = )` |
| `CALL SYMPUTX('m', v);`                           | `sas_macro_symputx(m = v)`                                                |
| `CALL SYMPUT('m', v);`                            | `sas_macro_symput(m = v)`                                                 |

``` r
s <- sas_session(
  work = list(dm = data.frame(usubjid = c("01-001", "01-002"), aval = c(3, NA)))
)
s |>
  sas_data_step(
    data = "q",
    set = "dm",
    end = "eof",
    \(df) {
      df |>
        dplyr::mutate(g = "abc") |>
        sas_macro_symputx(n = as.numeric(dplyr::row_number()), .when = eof) |>
        sas_data_output("q", attrs = sas_attrs(g = sas_char(length = 5, label = "G")))
    }
  )
# LENGTH g $5: the length of g
m <- sas_meta(s)$q
m@lengths[[match("g", m@names)]]
#> [1] 5
# the macro variable n, set on the last row
sas_macro_vars(s)$n
#> [1] "2"
```
