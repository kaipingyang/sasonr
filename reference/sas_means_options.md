# Options of the PROC MEANS and PROC SUMMARY statement

Builds the `options` argument of `sas_proc_means()` and
`sas_proc_summary()`: one argument per option of the PROC statement that
sasonr implements, with the default of the statement. An option that is
not an argument here is not implemented. A plain list (`options =
list(nway = TRUE, maxdec = 2)`) is accepted too and checked by the same
rules. The input data set (`data`) and the statistic keywords (`stats`)
are arguments of the procedure, not options. `sas_summary_options()` is
the same function.

## Usage

``` r
sas_means_options(
  noprint = FALSE,
  print = FALSE,
  nway = FALSE,
  missing = FALSE,
  descending = FALSE,
  order = NULL,
  maxdec = NULL,
  fw = NULL,
  alpha = NULL,
  vardef = NULL,
  qntldef = NULL,
  pctldef = NULL,
  qmethod = NULL,
  exclnpwgt = FALSE,
  nonobs = FALSE,
  idmin = FALSE,
  threads = FALSE,
  nothreads = FALSE,
  notrap = FALSE,
  stackodsoutput = FALSE
)

sas_summary_options(
  noprint = FALSE,
  print = FALSE,
  nway = FALSE,
  missing = FALSE,
  descending = FALSE,
  order = NULL,
  maxdec = NULL,
  fw = NULL,
  alpha = NULL,
  vardef = NULL,
  qntldef = NULL,
  pctldef = NULL,
  qmethod = NULL,
  exclnpwgt = FALSE,
  nonobs = FALSE,
  idmin = FALSE,
  threads = FALSE,
  nothreads = FALSE,
  notrap = FALSE,
  stackodsoutput = FALSE
)
```

## Arguments

  - noprint:
    
    No printed table (PROC MEANS).

  - print:
    
    A printed table (PROC SUMMARY prints nothing without it).

  - nway:
    
    Only the combination of all CLASS variables in the output data sets.

  - missing:
    
    Missing values of CLASS variables form groups.

  - descending:
    
    The OUTPUT data sets list the types in descending order.

  - order:
    
    The order of the CLASS levels: `"internal"` (the default),
    `"formatted"`, `"freq"` or `"data"` (`"unformatted"` is
    `"internal"`).

  - maxdec:
    
    The number of decimals of the printed statistics (0 to 8).

  - fw:
    
    The field width of the printed statistics (12 by default).

  - alpha:
    
    The confidence level of the confidence limits is `1 - alpha` (0.05
    by default).

  - vardef:
    
    The divisor of the variance: `"df"` (the default), `"n"`, `"wdf"` or
    `"weight"` (`"wgt"`).

  - qntldef, pctldef:
    
    The definition of the quantiles (1 to 5; 5 by default); the two
    names are the same option.

  - qmethod:
    
    The quantile method: only `"os"`.

  - exclnpwgt:
    
    Observations with a weight that is not positive are left out.

  - nonobs:
    
    No N Obs column in the printed table.

  - idmin:
    
    The ID values of the minimum instead of the maximum.

  - threads, nothreads, notrap:
    
    Accepted; they do not change the results.

  - stackodsoutput:
    
    The ODS OUTPUT Summary data set with one row per analysis variable
    (`stackods = TRUE` is the same option). The listing and the HTML
    view do not change; that data set is not supported, so
    `sas_ods_output()`, `as_tibble()` and an `ODS OUTPUT Summary=`
    request stop with an "unsupported" error.

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_means_options(nway = TRUE, maxdec = 2)
#> <sasonr PROC MEANS options>
#>   nway = TRUE
#>   maxdec = 2
df <- data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))
df |>
  sas_proc_means(
    options = sas_means_options(maxdec = 1),
    stats = c(n, mean),
    class = arm,
    var = aval
  )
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
#> A        2    2             1.5
#> 
#> B        1    1             4.0
#> -------------------------------
```
