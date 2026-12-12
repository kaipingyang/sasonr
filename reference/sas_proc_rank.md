# PROC RANK

The procedure form of PROC RANK: one step on a data frame, without a
session. The result is a value (a `sasonr_proc_result`) that holds the
OUT= data set and the messages of the step. PROC RANK prints nothing:
its product is the OUT= data set, which `sas_out()` gives.

## Usage

``` r
sas_proc_rank(
  data,
  ...,
  out = NULL,
  options = NULL,
  .settings = sas_settings()
)
```

## Arguments

  - data:
    
    A data frame (the input data set).

  - ...:
    
    The statements, as arguments named after them.

  - out:
    
    The name of the OUT= data set (a string). Without it the step stops
    with an "unsupported" error: the default DATAn name of the data set
    is not implemented.

  - options:
    
    The options of the PROC statement: `sas_rank_options()`, or a list
    of them.

  - .settings:
    
    The settings the procedure reads: `sas_settings()`.

## Value

A `sasonr_proc_result`: `sas_out()` the OUT= data set (with the label,
format and length of each variable as column attributes), `sas_log()`
the messages, `res$call` the call. PROC RANK writes no ODS table and no
listing, so `as_tibble()` and `sas_tables()` have no table to give;
printing the result shows the log and the OUT= data set.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `data` names a data set of the session (`data = "scores"`, or with
data set options `data = sas_dataset("scores", where = sas_expr("aval
> 0"))`), and the step writes the log and the OUT= data set of the
session. Inside `sas_proc_step()` the call is not run as written: the
step gives it the data set of the session and the settings of the
session.

The options of the PROC statement are one argument, `options`
(`sas_rank_options()` or a plain list). `data` and `out` are arguments
of their own. Each statement is an argument named after it, in the order
of the step: `var`, `ranks` and `by` as variable names (`by = c(trt,
desc(visit))`) or as the statement's text, a WHERE condition built by
`sas_expr()`, and LABEL as a named vector for the RANKS variables
(`label = c(raval = "Rank of value")`). A value held in a variable is
injected with `!!`.

Without `ranks` the VAR variables are replaced by their ranks (with the
label "Values of x Were Replaced by Ranks" and no format); with it the
ranks are new variables at the end, labelled "Rank for Variable x".
Without `var` every numeric variable that is not a BY variable is
ranked. Missing values are not ranked: they stay missing (a special
missing value stays the same) and do not count as values.

## Examples

``` r
scores <- data.frame(
  trt = c("A", "A", "A", "B", "B"),
  aval = c(12, 7, 12, 3, 9)
)
res <- scores |>
  sas_proc_rank(
    out = "ranked",
    options = sas_rank_options(groups = 2),
    by = trt,
    var = aval,
    ranks = grp
  )
sas_out(res)
#> # A tibble: 5 × 3
#>   trt    aval   grp
#>   <chr> <dbl> <dbl>
#> 1 A        12     1
#> 2 A         7     0
#> 3 A        12     1
#> 4 B         3     0
#> 5 B         9     1
```
