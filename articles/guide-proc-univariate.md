# PROC UNIVARIATE

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC UNIVARIATE describes the distribution of numeric variables:

  - moments;
  - basic measures of location and variability;
  - tests for location;
  - quantiles;
  - extreme observations.

With NOPRINT and an OUTPUT statement, it writes chosen statistics to a
data set instead.

sasonr runs a PROC UNIVARIATE step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on a data frame, with `sas_proc_univariate()`.

## Run a SAS program

The program below prints the analysis of `sbp`, then writes three
statistics per arm to the data set `stats`:

``` r
res <- sas_run(
  "
options nocenter;
data vitals;
  input arm $ sbp @@;
  datalines;
A 128 A 124 A 135 A 131 A 118 B 121 B 140 B 126 B 133 B 119
;
run;
title 'Systolic blood pressure';
proc univariate data=vitals;
  var sbp;
run;
proc univariate data=vitals noprint;
  by arm;
  var sbp;
  output out=stats n=n mean=mean median=median;
run;
"
)
cat(sas_ods_listing(res), sep = "\n")
#> Systolic blood pressure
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
res$work$stats
#> # A tibble: 2 × 4
#>   arm       n  mean median
#>   <chr> <dbl> <dbl>  <dbl>
#> 1 A         5  127.    128
#> 2 B         5  128.    126
```

## Run the step in a session

The translation of a program writes each PROC UNIVARIATE step as one
call of `sas_proc_step()`, and `sas_run()` runs that same call. Inside
it is the call of the procedure, `sas_proc_univariate()`. It is written
as for a data frame, except that `data` names a data set of the session.

The parts of the step map to arguments of `sas_proc_univariate()`:

| SAS                                 | R argument | Example                                                                        |
| ----------------------------------- | ---------- | ------------------------------------------------------------------------------ |
| `DATA=`                             | `data`     | `data = "vitals"`                                                              |
| other options of the PROC statement | `options`  | `options = sas_univariate_options(noprint = TRUE, pctldef = 4, vardef = "df")` |
| VAR statement                       | `var`      | `var = sbp`                                                                    |
| CLASS statement                     | `class`    | `class = arm`                                                                  |
| BY statement                        | `by`       | `by = arm`                                                                     |
| WEIGHT statement                    | `weight`   | `weight = w`                                                                   |
| WHERE statement                     | `where`    | `where = sas_expr("arm = 'B'")`                                                |
| FORMAT statement                    | `format`   | `format = c(sbp = "5.1")`                                                      |
| LABEL statement                     | `label`    | `label = c(sbp = "Systolic BP")`                                               |
| OUTPUT statement                    | `output`   | `output = sas_univariate_output(out = "stats", mean = mean)`                   |

`options` also takes a plain list, such as `list(noprint = TRUE)`.

For the second step of the program, the translation writes this call.
Here it runs in a session of your own:

``` r
s <- sas_session(work = list(vitals = res$work$vitals))

s |>
  sas_proc_step(
    sas_proc_univariate(
      data = "vitals",
      options = sas_univariate_options(noprint = TRUE),
      by = arm,
      var = sbp,
      output = sas_univariate_output(
        out = "stats",
        n = n,
        mean = mean,
        median = median
      )
    )
  )

sas_work(s)$stats
#> # A tibble: 2 × 4
#>   arm       n  mean median
#>   <chr> <dbl> <dbl>  <dbl>
#> 1 A         5  127.    128
#> 2 B         5  128.    126
```

The step:

  - reads the data set from the session;
  - gives it to the procedure with the labels, formats and lengths of
    the session;
  - uses the session’s settings (LINESIZE, user formats, titles);
  - writes the listing, the log and the OUTPUT data sets of the session.

A CLASS variable instead of BY, with quartiles in the OUTPUT data set:

``` r
s |>
  sas_proc_step(
    sas_proc_univariate(
      data = "vitals",
      options = sas_univariate_options(noprint = TRUE),
      class = arm,
      var = sbp,
      output = sas_univariate_output(out = "q", q1 = q1, median = median, q3 = q3)
    )
  )

sas_work(s)$q
#> # A tibble: 2 × 4
#>   arm      q3 median    q1
#>   <chr> <dbl>  <dbl> <dbl>
#> 1 A       131    128   124
#> 2 B       133    126   121
sas_log(s, echo = FALSE)
#> NOTE: The data set WORK.STATS has 2 observations and 4 variables.
#> NOTE: The data set WORK.Q has 2 observations and 4 variables.
```

## Run the procedure on a data frame

Called on its own, `sas_proc_univariate()` runs the step on a data
frame, without a session. It returns the result of the step as a value.
The step is built and computed as the step of a program.

Nothing is printed when the result is made; printing it shows the
output. This page chooses the listing with `options(sasonr.print =
"listing")`.

``` r
options(sasonr.print = "listing")
vitals <- res$work$vitals

u <- vitals |>
  sas_proc_univariate(
    var = sbp,
    .settings = sas_settings(titles = "Systolic blood pressure")
  )
u
#> Systolic blood pressure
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
```

The settings are an argument. Here they give the TITLE line, which heads
the output of each analysis variable, as in a session.

### The parts of the result

[Procedures](https://kaipingyang.github.io/sasonr/articles/procedures.md)
explains how a result prints and how to take its parts. For PROC
UNIVARIATE:

  - `res@out` gives the data set of an OUTPUT statement;
  - `res@ods` stops with an “unsupported” error: the ODS OUTPUT data
    sets of the PROC UNIVARIATE tables are not available yet.

<!-- end list -->

``` r
u$call
#> sas_proc_univariate(data = vitals, var = sbp, .settings = sas_settings(titles = "Systolic blood pressure"))
```

An OUTPUT data set from a step with NOPRINT and a WHERE condition:

``` r
st <- vitals |>
  sas_proc_univariate(
    options = sas_univariate_options(noprint = TRUE),
    var = sbp,
    where = sas_expr("arm = 'B'"),
    output = sas_univariate_output(out = "stats", mean = mean, std = sd)
  )
st
#> <sasonr procedure result: 0 ODS tables, 1 output data set (STATS), 0 messages, no listing>
st@out$stats
#> # A tibble: 1 × 2
#>    mean    sd
#>   <dbl> <dbl>
#> 1  128.  8.70
attr(st@out$stats$mean, "label")
#> [1] "the mean, sbp"
```

## What fails loud

The printed output is implemented for VAR without BY, CLASS, WEIGHT or
an OUTPUT statement; with those, the step needs NOPRINT.

These stop with a `sasonr_unsupported` condition:

  - options of the PROC statement other than NOPRINT, PCTLDEF= and
    VARDEF=;
  - the statements FREQ, ID, HISTOGRAM, QQPLOT, PROBPLOT, PPPLOT,
    CDFPLOT and INSET;
  - OUTPUT statistics that are not implemented;
  - printed output with BY, CLASS, WEIGHT or OUTPUT (without NOPRINT).

<!-- end list -->

``` r
tryCatch(
  vitals |> sas_proc_univariate(by = arm, var = sbp),
  sasonr_unsupported = conditionMessage
)
#> [1] "Unsupported: PROC UNIVARIATE printed output with BY, CLASS, WEIGHT or OUTPUT (SAS line 1)"
```
