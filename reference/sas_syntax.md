# SAS syntax inside the R arguments of the step verbs

Marks a string as SAS syntax, where the verbs and `sas_dataset()` have
no R form for it yet; plain strings are names or values only.
`sas_expr()` is a SAS expression (a WHERE condition), `sas_vars()` a SAS
variable list (`x1-x5`, `a--c`, `pre:`). The text is checked when the
helper is called.

## Usage

``` r
sas_expr(text)

sas_vars(text)
```

## Arguments

  - text:
    
    The SAS syntax, a single string.

## Value

The text with class `sas_expr` or `sas_vars` (and `sas_stmt_text`).

## Examples

``` r
a <- data.frame(x = 1:3, y = c("a", "b", "a"))
a |> sas_proc_print(where = sas_expr("x > 1 and y = 'a'"))
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> Obs    x    y
#> 
#>  3     3    a
#> # 2 of 3 observations left out by WHERE or data set options
sas_vars("x1-x3 y")
#> <sas_stmt_text> x1-x3 y
```
