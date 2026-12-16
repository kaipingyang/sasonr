# PROC UNIVARIATE

The procedure form of PROC UNIVARIATE: one step on a data frame, without
a session. The result is a value (a `sasonr_proc_result`) that holds the
printed output (one table per analysis variable: the moments, the basic
measures, the tests for location, the quantiles and the extreme
observations), the OUTPUT data sets, the listing and the messages of the
step; nothing is printed until the result is printed.

## Usage

``` r
sas_proc_univariate(data, ..., options = NULL, .settings = sas_settings())
```

## Arguments

  - data:
    
    A data frame (the input data set).

  - ...:
    
    The statements, as arguments named after them.

  - options:
    
    The options of the PROC statement: `sas_univariate_options()`, or a
    list of them.

  - .settings:
    
    The settings the procedure reads (LINESIZE, the user formats, the
    TITLE lines above the output of each analysis variable, ...):
    `sas_settings()`.

## Value

A `sasonr_proc_result`, as for `sas_proc_means()`: printing it shows the
output; `res@out` gives an OUTPUT data set, `sas_ods_listing()` the
listing and `sas_log()` the messages; `res$call` the call. The ODS
OUTPUT data sets of its tables are not available yet: `sas_ods_output()`
stops with an "unsupported" error; `res$tables` holds the tables as the
listing shows them.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `data` names a data set of the session (`data = "vitals"`, or with
data set options `data = sas_dataset("vitals", where = sas_expr("sbp
> 0"))`), and the step writes the log, the listing and the OUTPUT data
sets of the session. Inside `sas_proc_step()` the call is not run as
written: the step gives it the data set of the session and the settings
of the session.

The options of the PROC statement are one argument, `options`
(`sas_univariate_options()` or a plain list). Each statement is an
argument named after it, in the order of the step (a statement given
twice is two arguments): variable names (`var = c(sbp, dbp)`, `by =
arm`), the statement's SAS text as strings (`var = "x1-x5"`), a WHERE
condition built by `sas_expr()`, FORMAT as a named vector (`format =
c(sbp = "8.1")`), LABEL as a named vector, and the OUTPUT statement
built by `sas_univariate_output()` (or its SAS text as a string, for
PCTLPTS= and PCTLPRE=). Statements: `var`, `output`, `where`, `format`,
`label`, `attrib`, `by`, `class`, `weight`. The printed output is
implemented without BY, CLASS, WEIGHT and OUTPUT; with them the step
needs `noprint = TRUE`. A value held in a variable is injected with
`!!`.

The variables of the data frame take their label, format, informat and
length from the column attributes, as for `sas_proc_means()`.

## Examples

``` r
vitals <- data.frame(sbp = c(128, 124, 135, 131, 118, 121, 140, 126, 133, 119))
res <- vitals |> sas_proc_univariate(var = sbp)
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
#> The UNIVARIATE Procedure
#> Variable:  sbp
#> 
#>                             Moments
#> 
#> N                          10    Sum Weights                 10
#> Mean                    127.5    Sum Observations          1275
#> Std Deviation      7.26100697    Variance            52.7222222
#> Skewness           0.28734399    Kurtosis            -0.8884838
#> Uncorrected SS         163037    Corrected SS             474.5
#> Coeff Variation    5.69490743    Std Error Mean      2.29613201
#> 
#> 
#>               Basic Statistical Measures
#> 
#>     Location                    Variability
#> 
#> Mean     127.5000     Std Deviation            7.26101
#> Median   127.0000     Variance                52.72222
#> Mode        .         Range                   22.00000
#>                       Interquartile Range     12.00000
#> 
#> 
#>            Tests for Location: Mu0=0
#> 
#> Test           -Statistic-    -----p Value------
#> 
#> Student's t    t  55.52817    Pr > |t|    <.0001
#> Sign           M         5    Pr >= |M|   0.0020
#> Signed Rank    S      27.5    Pr >= |S|   0.0020
#> 
#> 
#> Quantiles (Definition 5)
#> 
#> Level         Quantile
#> 
#> 100% Max         140.0
#> 99%              140.0
#> 95%              140.0
#> 90%              137.5
#> 75% Q3           133.0
#> 50% Median       127.0
#> 25% Q1           121.0
#> 10%              118.5
#> 5%               118.0
#> 1%               118.0
#> 0% Min           118.0
#> 
#> 
#>         Extreme Observations
#> 
#> ----Lowest----        ----Highest---
#> 
#> Value      Obs        Value      Obs
#> 
#>   118        5          128        1
#>   119       10          131        4
#>   121        6          133        9
#>   124        2          135        3
#>   126        8          140        7
# an OUTPUT data set, without printed output
res <- vitals |>
  sas_proc_univariate(
    options = sas_univariate_options(noprint = TRUE),
    var = sbp,
    output = sas_univariate_output(out = "stats", mean = m, median = md)
  )
res@out$stats
#> # A tibble: 1 × 2
#>       m    md
#>   <dbl> <dbl>
#> 1  128.   127
```
