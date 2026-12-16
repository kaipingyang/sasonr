# The OUTPUT statement of PROC MEANS and SUMMARY as an R argument

Builds the `output` argument of `sas_proc_means()` and
`sas_proc_summary()`: the output data set and, for each statistic, the
names of its variables. `sas_summary_output()` is the same function.

## Usage

``` r
sas_means_output(
  out = NULL,
  ...,
  autoname = FALSE,
  autolabel = FALSE,
  noinherit = FALSE,
  inherit = FALSE,
  keeplen = FALSE,
  levels = FALSE,
  ways = FALSE
)

sas_summary_output(
  out = NULL,
  ...,
  autoname = FALSE,
  autolabel = FALSE,
  noinherit = FALSE,
  inherit = FALSE,
  keeplen = FALSE,
  levels = FALSE,
  ways = FALSE
)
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

  - autoname, autolabel, noinherit, inherit, keeplen, levels, ways:
    
    Options of the OUTPUT statement.

## Value

The OUTPUT statement as text (class `sas_stmt_text`), which the verbs
read.

## Examples

``` r
sas_means_output(out = "stats", mean = c(m_x, m_y), std = c(sd_x = x), n = TRUE, autoname = TRUE)
#> <sas_stmt_text> out=stats mean=m_x m_y std(x)=sd_x n= / autoname
```
