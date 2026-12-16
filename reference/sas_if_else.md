# IF-THEN/ELSE and SELECT groups that run each branch only on its rows

`sas_if_else()` and `sas_select()` assign a value as an IF-THEN/ELSE
statement and a SELECT group of a DATA step assign it. Call them inside
`dplyr::mutate()`, or with vectors of one length.

## Usage

``` r
sas_if_else(..., .else)

sas_select(..., .x = NULL, .otherwise)
```

## Arguments

  - ...:
    
    Branches: two-sided formulas `condition ~ value` (in the value form
    of `sas_select()`, with `.x`, `when_values ~ value`). A condition
    gives one value per row or one value for all rows; a value gives one
    value (or a one-row data frame) for all rows of its branch, or one
    per row.

  - .else, .otherwise:
    
    The value of the rows that no branch takes.

  - .x:
    
    The SELECT expression of the value form of `sas_select()`; `NULL`:
    the left sides are conditions.

## Value

A vector with one value per row in the common type of the values; for
data-frame branches a data frame (a tibble) with one column per variable
that a branch assigns.

## Details

|                                                                          |                                                                                           |
| ------------------------------------------------------------------------ | ----------------------------------------------------------------------------------------- |
| SAS statements                                                           | R call                                                                                    |
| `if c1 then x = v1; else if c2 then x = v2; else x = v;`                 | `x = sas_if_else(c1 ~ v1, c2 ~ v2, .else = v)`                                            |
| `if c1 then x = v1;`                                                     | `x = sas_if_else(c1 ~ v1, .else = x)`                                                     |
| `select; when (c1) x = v1; otherwise x = v; end;`                        | `x = sas_select(c1 ~ v1, .otherwise = v)`                                                 |
| `select (e); when (1) x = v1; when (2, 3) x = v2; otherwise x = v; end;` | `x = sas_select(.x = e, 1 ~ v1, c(2, 3) ~ v2, .otherwise = v)`                            |
| `if c then do; a = 1; b = a + 1; end;`                                   | `sas_if_else(c ~ tibble::tibble(a = 1, b = a + 1), .else = tibble::tibble(a = a, b = b))` |

How the rows are taken:

  - The branches are taken in order. A condition is evaluated only on
    the rows that no earlier branch took. Its truth is the SAS truth of
    `sas_true()`: a missing value and 0 are false (a logical `NA` too).

  - A value is evaluated only on the rows of its branch. A value that
    would raise a NOTE or a data error on the other rows raises none
    there, as in a DATA step that runs row by row.

  - In the value form of `sas_select()`, `.x` is the SELECT expression,
    evaluated once per row. The left side of each branch is a WHEN
    value, or several of them in `c()` or `list()`. A row takes the
    first branch with a value equal to its SELECT value under the SAS
    comparison rules of `sas_eq()`: character values are compared after
    padding the shorter one with blanks, and a missing value equals only
    the same kind of missing value (`.` is not `.A`). Without `.x` the
    left sides are conditions.

The value form is shaped like `dplyr::case_match()` (`.x`, then `values
~ value`), with these differences: the values are compared by the
comparison rules above (not by `vctrs::vec_in()`), each value of a
branch is evaluated only on the rows that no earlier value matched, and
`.otherwise` takes the place of `.default` (without it a row that no
branch takes is an error, not missing).

Rows that no branch takes:

  - `sas_if_else()`: they take `.else`. For an IF statement without ELSE
    give the variable itself, `x = sas_if_else(c ~ v, .else = x)`: the
    rows keep its current value. Without `.else` such rows are an error
    (the helper does not guess which variable the call assigns).

  - `sas_select()` without `.otherwise`: an error of class
    `sasonr_select_unmatched`, the error of a SELECT group in which no
    WHEN clause matches and no OTHERWISE clause is present ("Unsatisfied
    WHEN clause and no OTHERWISE clause"); the DATA step stops at that
    row.

A branch can assign several variables: its value is a data frame
(`tibble::tibble(a = 1, b = a + 1)`; a later column may use an earlier
one, as the statements of a DO block run in order). Call the helper
without a name in `dplyr::mutate()`, which unpacks the data frame into
its columns. A variable that a branch does not assign keeps its current
value on the rows of that branch (a new variable is missing). The values
of one variable must have compatible types.

Unlike `sas_fn_ifn()` and `sas_fn_ifc()` (the IFN and IFC functions),
which evaluate all their arguments on every row, and unlike
`dplyr::case_when()`, which computes every value on every row and then
picks one, a value here is computed only for the rows that take it.

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_cumsum()`, `sas_eq()`, `sas_first()`,
`sas_fn_lag()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
df <- data.frame(x = c(4, 0, NA, 9))
# an ELSE IF chain; a missing x is false in both conditions
dplyr::mutate(
  df,
  g = sas_if_else(sas_gt(x, 5) ~ "hi", sas_gt(x, 1) ~ "md", .else = "lo")
)
#>    x  g
#> 1  4 md
#> 2  0 lo
#> 3 NA lo
#> 4  9 hi
# the division runs only on the rows where x is not 0 (no NOTE for 1 / 0)
dplyr::mutate(
  df,
  r = sas_if_else(sas_fn_missing(x) ~ -1, sas_ne(x, 0) ~ sas_div(1, x), .else = 0)
)
#>    x          r
#> 1  4  0.2500000
#> 2  0  0.0000000
#> 3 NA -1.0000000
#> 4  9  0.1111111
# an IF without ELSE: x keeps its value where the condition is false
dplyr::mutate(df, x = sas_if_else(sas_gt(x, 5) ~ 5, .else = x))
#>    x
#> 1  4
#> 2  0
#> 3 NA
#> 4  5
# a SELECT group with WHEN values
dplyr::mutate(df, s = sas_select(.x = x, 4 ~ "four", c(0, 9) ~ "zero/nine", .otherwise = "other"))
#>    x         s
#> 1  4      four
#> 2  0 zero/nine
#> 3 NA     other
#> 4  9 zero/nine
# a DO block that assigns two variables
dplyr::mutate(
  df,
  sas_if_else(sas_gt(x, 1) ~ tibble::tibble(a = x, b = a * 2), .else = tibble::tibble(a = 0, b = 0))
)
#>    x a  b
#> 1  4 4  8
#> 2  0 0  0
#> 3 NA 0  0
#> 4  9 9 18
```
