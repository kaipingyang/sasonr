# The OUTPUT statement of PROC UNIVARIATE as an R argument

Builds the `output` argument of `sas_proc_univariate()`: the output data
set and, for each statistic, the names of its variables. PCTLPTS= and
PCTLPRE= are given as the statement's SAS text (a string).

## Usage

``` r
sas_univariate_output(out = NULL, ...)
```

## Arguments

  - out:
    
    The output data set (a name, with data set options in SAS form if
    any, as `data` of the verbs).

  - ...:
    
    One argument per statistic, named by its keyword: names for the
    analysis variables in the order of VAR (`mean = c(m1, m2)`), names
    given to chosen variables (`std = c(sd_x = x)`, new name =
    variable), or `TRUE` for the default names (`n = TRUE`).

## Value

The OUTPUT statement as text (class `sas_stmt_text`), which the verb
reads.

## Examples

``` r
sas_univariate_output(out = "q", median = md, q3 = up)
#> <sas_stmt_text> out=q median=md q3=up
```
