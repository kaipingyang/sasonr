# PROC MEANS and PROC SUMMARY

The procedure form of PROC MEANS and PROC SUMMARY: one step on a data
frame, without a session. The result is a value (a `sasonr_proc_result`)
that holds the ODS tables, the OUTPUT data sets, the listing and the
messages of the step; nothing is printed until the result is printed.

## Usage

``` r
sas_proc_means(
  data,
  ...,
  options = NULL,
  stats = NULL,
  .settings = sas_settings()
)

sas_proc_summary(
  data,
  ...,
  options = NULL,
  stats = NULL,
  .settings = sas_settings()
)
```

## Arguments

  - data:
    
    A data frame (the input data set).

  - ...:
    
    The statements, as arguments named after them.

  - options:
    
    The options of the PROC statement: `sas_means_options()`, or a list
    of them.

  - stats:
    
    The statistic keywords as names or strings (`stats = c(n, mean,
    std)`); without them N, MEAN, STD, MIN and MAX.

  - .settings:
    
    The settings the procedure reads (LINESIZE, the user formats, the
    TITLE lines that head the listing, ...): `sas_settings()`.

## Value

A `sasonr_proc_result`. Printing it shows the log, the listing and the
OUTPUT data sets, and the HTML document in the viewer when R runs
interactively with one; a knitr document shows the HTML document.
`options(sasonr.print = )` chooses the parts
([sasonr\_print](https://kaipingyang.github.io/sasonr/reference/sasonr_print.md)).
The parts: `as_tibble()` and `tidy()` the Summary table as its ODS
OUTPUT data set (the BY variables in front), `glance()` one row of facts
about the step, `sas_ods_output()` the ODS OUTPUT data sets of the
tables, `res$tables` the tables as the listing shows them, `res@out` an
OUTPUT data set, `sas_ods_listing()`, `sas_log()` (the WARNINGs and
NOTEs of the computation), `sas_ods_html()`; `res$call` the call.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `data` names a data set of the session (`data = "adlb"`, or with
data set options `data = sas_dataset("adlb", where = sas_expr("aval
> 0"))`), and the step writes the log, the listing and the OUTPUT data
sets of the session. Inside `sas_proc_step()` the call is not run as
written: the step gives it the data set of the session and the settings
of the session.

The options of the PROC statement are one argument, `options`
(`sas_means_options()` or a plain list). `data` and `stats` (the
statistic keywords) are arguments of their own. Each statement is an
argument named after it, in the order of the step (a statement given
twice is two arguments): variable names (`class = c(arm, week)`, `var =
aval`, `by = c(arm, desc(week))`), the statement's SAS text as strings
(`var = "x1-x5"`), a WHERE condition built by `sas_expr()`, FORMAT as a
named vector (`format = c(aval = "8.2")`), LABEL as a named vector, and
the OUTPUT statement built by `sas_means_output()`. Statements: `var`,
`class`, `by`, `id`, `where`, `freq`, `weight`, `types`, `ways`,
`output`, `format`, `label`, `attrib`. A value held in a variable is
injected with `!!`.

The variables of the data frame take their label, format, informat and
length from the column attributes (`label`, the format attribute of
haven, `sasonr.length`); a column without them gets the defaults
(character length the longest value in bytes, numbers 8, no format).
Character, double and integer columns are accepted, and Date, POSIXct
(UTC) and hms columns are converted. A data frame that carries sort
information (the `sasonr.sortedby` attribute, which the metadata of a
sorted data set puts on it) fails loud, as in `sas_work_add()`: the sort
information of a data frame is not checked yet.

## Examples

``` r
adlb <- data.frame(arm = c("A", "A", "B", "B"), aval = c(10.2, 11.8, 10.9, 10.4))
res <- adlb |> sas_proc_means(stats = c(n, mean), class = arm, var = aval)
res
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#>    Analysis Variable : aval
#> 
#>          N
#> arm    Obs    N            Mean
#> -------------------------------
#> A        2    2      11.0000000
#> 
#> B        2    2      10.6500000
#> -------------------------------
tibble::as_tibble(res)
#> # A tibble: 2 × 4
#>   arm    NObs aval_N aval_Mean
#>   <chr> <dbl>  <dbl>     <dbl>
#> 1 A         2      2      11  
#> 2 B         2      2      10.6
# an OUTPUT data set, with PROC SUMMARY (no printed table)
res <- adlb |>
  sas_proc_summary(
    options = sas_means_options(nway = TRUE),
    class = arm,
    var = aval,
    output = sas_means_output(out = "stats", mean = m_aval)
  )
res@out$stats
#> # A tibble: 2 × 4
#>   arm   `_TYPE_` `_FREQ_` m_aval
#>   <chr>    <dbl>    <dbl>  <dbl>
#> 1 A            1        2   11  
#> 2 B            1        2   10.6
```
