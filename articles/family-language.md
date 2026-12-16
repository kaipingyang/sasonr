# The SAS language in R code

``` r
library(sasonr)
```

SAS values follow rules that base R does not have. A missing value is
smaller than every number. Trailing blanks do not count when character
values are compared. A condition is true when it is neither 0 nor
missing.

sasonr gives each SAS operator an R function with these rules.
Translated scripts call them, and you can use them in your own `dplyr`
code.

## Operators

| SAS                                 | R                                                                            | rule that differs from base R                                   |
| ----------------------------------- | ---------------------------------------------------------------------------- | --------------------------------------------------------------- |
| `=`, `^=`, `<`, `<=`, `>`, `>=`     | `sas_eq()`, `sas_ne()`, `sas_lt()`, `sas_le()`, `sas_gt()`, `sas_ge()`       | missing compares low; trailing blanks ignored; result 1 or 0    |
| `=:` and the other colon modifiers  | `sas_eq(..., colon = TRUE)`                                                  | compares the prefixes                                           |
| `AND`, `OR`, `NOT`                  | `sas_and()`, `sas_or()`, `sas_not()`                                         | missing is false                                                |
| `+`, `-`, `*`, `/`, `**`, unary `-` | `sas_add()`, `sas_sub()`, `sas_mul()`, `sas_div()`, `sas_pow()`, `sas_neg()` | missing in, missing out; division by 0 gives missing and a NOTE |
| `\\|\\|`                            | `sas_concat()`                                                               | numbers are written with BEST12.                                |
| `<>`, `><`                          | `sas_max_op()`, `sas_min_op()`                                               | missing is the smallest value                                   |
| `IN (…)`, `BETWEEN … AND …`         | `sas_in()`, `sas_between()`                                                  | trailing blanks ignored                                         |
| a condition in `IF`/`WHERE`         | `sas_true()`                                                                 | turns 1/0/missing into `TRUE`/`FALSE`                           |

``` r
# trailing blanks do not count
sas_eq("AB  ", "AB")
#> [1] 1
# 1
# a missing value is smaller than every number
sas_lt(NA, -1e300)
#> [1] 1
# 1
# a missing operand gives a missing result
sas_add(c(1, NA), 2)
#> [1]  3 NA
# 3 NA
# a number is written right-aligned in 12 columns
sas_concat("n=", 5)
#> [1] "n=           5"
# "n=           5"
# a missing value and 0 are false
sas_true(c(1, 0, NA, -2))
#> [1]  TRUE FALSE FALSE  TRUE
# TRUE FALSE FALSE TRUE
```

In `dplyr::filter()`, wrap the condition in `sas_true()`:

``` r
df <- data.frame(x = c("AB  ", "CD  "))
# keep the rows where a padded value equals "AB"
dplyr::filter(df, sas_true(sas_eq(x, "AB")))
#>      x
#> 1 AB
```

## Missing values

`sas_missing()` gives the ordinary missing value `.` or a special
missing value such as `.A`. `sas_as_char()` gives a character value of a
fixed length.

``` r
a <- sas_missing(".A")
# a special missing value is a missing value
sas_fn_missing(a)
#> [1] 1
# 1
# a special missing value is not equal to the ordinary one
sas_eq(a, NA)
#> [1] 0
# 0
# a character value of length 3
sas_as_char("A", 3)
#> [1] "A  "
# "A  "
```

## IF-THEN/ELSE and SELECT

`sas_if_else()` is an IF-THEN/ELSE chain. `sas_select()` is a SELECT
group. Each branch is computed only on the rows that reach it. So a
division in one branch writes no NOTE for the rows of another branch.

``` r
df <- data.frame(x = c(4, 0, NA, 9))
# IF x > 5 THEN g = 'hi'; ELSE IF x > 1 THEN g = 'md'; ELSE g = 'lo';
dplyr::mutate(
  df,
  g = sas_if_else(sas_gt(x, 5) ~ "hi", sas_gt(x, 1) ~ "md", .else = "lo")
)
#>    x  g
#> 1  4 md
#> 2  0 lo
#> 3 NA lo
#> 4  9 hi
# the division runs only where x is not 0
dplyr::mutate(
  df,
  r = sas_if_else(
    sas_fn_missing(x) ~ -1,
    sas_ne(x, 0) ~ sas_div(1, x),
    .else = 0
  )
)
#>    x          r
#> 1  4  0.2500000
#> 2  0  0.0000000
#> 3 NA -1.0000000
#> 4  9  0.1111111
# SELECT (x); WHEN (4) …; WHEN (0, 9) …; OTHERWISE …;
dplyr::mutate(
  df,
  s = sas_select(
    .x = x,
    4 ~ "four",
    c(0, 9) ~ "zero/nine",
    .otherwise = "other"
  )
)
#>    x         s
#> 1  4      four
#> 2  0 zero/nine
#> 3 NA     other
#> 4  9 zero/nine
```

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

## BY groups, RETAIN and LAG

| SAS                          | R                           |
| ---------------------------- | --------------------------- |
| `FIRST.v`, `LAST.v`          | `sas_first()`, `sas_last()` |
| `RETAIN v; IF … THEN v = x;` | `sas_retain(x, .when = …)`  |
| `total + x;` (sum statement) | `sas_cumsum()`              |
| `IF … THEN y = LAG(x);`      | `sas_fn_lag(x, .when = …)`  |

``` r
g <- c("a", "a ", "b")
# FIRST.g: trailing blanks do not count, so the first two rows are one group
sas_first(g)
#> [1] 1 0 1
# 1 0 1
sas_last(g)
#> [1] 0 1 1
# 0 1 1
# retain last; if x > 0 then last = x;
x <- c(3, -1, 5, -2)
sas_retain(x, .when = x > 0)
#> [1] 3 3 5 5
# 3 3 5 5
# total + x; a missing value adds 0
sas_cumsum(c(1, NA, 2))
#> [1] 1 1 3
# 1 1 3
# if x > 1 then y = lag(x);  (y is used only where x > 1)
x <- c(1, 2, 0, 3)
sas_fn_lag(x, .when = x > 1)
#> [1]  1 NA  0  2
# 1 NA 0 2
```
