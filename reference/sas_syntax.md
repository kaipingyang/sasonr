# SAS syntax inside the R arguments of the step verbs

Marks a string as SAS syntax, where the verbs and `sas_dataset()` have
no R form for it yet; plain strings are names or values only.
`sas_expr()` is a SAS expression (a WHERE condition), `sas_vars()` a SAS
variable list (`x1-x5`, `a--c`, `pre:`). The text is checked when the
helper is called.

## Usage

``` r
sas_vars(text)

sas_expr(text)
```

## Arguments

  - text:
    
    The SAS syntax, a single string (or a `sas_expr` object).

## Value

Outside a dplyr verb, the text with class `sas_expr` or `sas_vars` (and
`sas_stmt_text`). Inside one, `sas_expr()` returns the value of the
expression.

## Details

Inside a dplyr verb, `sas_expr()` evaluates the expression on the
current data, with the WHERE rules of SAS:

  - in `dplyr::filter()` it gives the SAS truth (a missing value
    compares below every number, trailing blanks of character values do
    not count), so `filter(df, sas_expr("x < 1"))` keeps the rows where
    `x` is missing;

  - in `dplyr::mutate()` and the other verbs it gives the SAS value (1
    or 0 for a comparison);

  - in a grouped data frame it sees the rows of the group, in a branch
    of `sas_if_else()` or `sas_select()` the rows of the branch.

Variable names are matched without regard to case. The text is parsed
once and kept; a variable that is not a column is an error. Printing a
`sas_expr` object shows the text and, where the expression has a plain R
form that gives the same result, that R form.

## Examples

``` r
a <- data.frame(x = c(1, NA, 3), y = c("a", "b", "a"))
a |> sas_proc_print(where = sas_expr("x > 1 and y = 'a'"))
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> Obs    x    y
#> 
#>  3     3    a
#> # 2 of 3 observations left out by WHERE or data set options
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
sas_expr("x < 2 and x ne 0.5")
#> <sas_expr> x < 2 and x ne 0.5
#> R form: (x < 2 | is.na(x)) & (x != 0.5 | is.na(x))
sas_vars("x1-x3 y")
#> <sas_stmt_text> x1-x3 y
```
