# PROC MEANS: log, listing and HTML output

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC MEANS computes descriptive statistics (N, mean, standard deviation,
minimum, maximum and more) of analysis variables, overall or by groups.

sasonr runs a PROC MEANS step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on a data frame, with `sas_proc_means()`.

While the HTML destination is open, a step has three outputs:

  - the **log**: the program lines with the NOTEs of each step;
  - the **listing**: the procedure output as text, laid out at
    `LINESIZE`;
  - the **HTML** document: the same tables in the blue-and-grey style of
    the HTML destination.

PROC MEANS builds its output once, as ODS tables (`sasonr_ods_table`).
The listing and the HTML document are both rendered from these tables,
so they always show the same numbers. This article uses one small
invented data set throughout.

## Run a SAS program

``` r
res <- sas_run(
  "
data trial;
  input arm $ visit week aval;
  datalines;
A 1 0 10.2
A 1 4 11.8
A 2 0 9.6
A 2 4 12.1
B 1 0 10.9
B 1 4 10.4
B 2 0 11.3
B 2 4 9.8
;
run;

title 'Change from baseline';
proc means data=trial n mean std min max maxdec=2;
  class arm week;
  var aval;
run;
"
)
```

### The log

`sas_log()` gives the program lines with their numbers and the NOTEs of
each step:

``` r
sas_log(res)
#> 1          
#> 2          data trial;
#> 3            input arm $ visit week aval;
#> 4            datalines;
#> 
#> NOTE: The data set WORK.TRIAL has 8 observations and 4 variables.
#> 13         ;
#> 14         run;
#> 15         
#> 16         title 'Change from baseline';
#> 17         proc means data=trial n mean std min max maxdec=2;
#> 18           class arm week;
#> 19           var aval;
#> 20         run;
#> 
#> NOTE: There were 8 observations read from the data set WORK.TRIAL.
#> NOTE: The PROCEDURE MEANS printed page 1.
```

`sas_log(res, echo = FALSE)` keeps only the messages. In a terminal with
colours, `print(res)` shows NOTEs in blue, WARNINGs in green and ERRORs
in red. The same log as HTML:

    #> Warning in file(con, "r"): file("") only supports open = "w+" and open = "w+b":
    #> using the former

### The listing

`sas_ods_listing(res)` gives the procedure output as text (`res$listing`
holds the lines of the listing file, with its page breaks). It has the
title, the procedure title, the CLASS columns and the statistic columns,
laid out at `LINESIZE` (here with MAXDEC=2):

``` r
cat(sas_ods_listing(res), sep = "\n")
#> Change from baseline
#> 
#> The MEANS Procedure
#> 
#>                                      Analysis Variable : aval
#> 
#>                               N
#> arm                 week    Obs    N            Mean         Std Dev         Minimum         Maximum
#> ----------------------------------------------------------------------------------------------------
#> A                      0      2    2            9.90            0.42            9.60           10.20
#> 
#>                        4      2    2           11.95            0.21           11.80           12.10
#> 
#> B                      0      2    2           11.10            0.28           10.90           11.30
#> 
#>                        4      2    2           10.10            0.42            9.80           10.40
#> ----------------------------------------------------------------------------------------------------
```

### The HTML document

`sas_ods_html()` writes the procedure output of a result as an HTML
document, with one table per ODS table under the titles. The document
embeds its style sheet, `system.file("css", "sasonr.css", package =
"sasonr")`.

``` r
sas_ods_html(res, file = "means.html")
```

The statistics are on the right under their headers. The CLASS levels
and the variable names are row headings on the left.
[Procedures](https://kaipingyang.github.io/sasonr/articles/procedures.md)
explains the HTML document of every procedure: the log after the tables,
`ODS HTML CLOSE;` and centring.

### BY groups

With a BY statement, each BY group gets its own table under a BY line,
in the listing and in the HTML document:

``` r
res_by <- sas_run(
  "
data trial;
  input arm $ visit week aval;
  datalines;
A 1 0 10.2
A 1 4 11.8
A 2 0 9.6
A 2 4 12.1
B 1 0 10.9
B 1 4 10.4
B 2 0 11.3
B 2 4 9.8
;
run;
proc sort data=trial; by arm; run;
title 'Analysis value by arm';
proc means data=trial n mean maxdec=1;
  by arm;
  var aval;
run;
"
)
cat(sas_ods_listing(res_by), sep = "\n")
#> Analysis value by arm
#> 
#> arm=A
#> 
#> The MEANS Procedure
#> 
#> Analysis Variable : aval
#> 
#> N            Mean
#> -----------------
#> 4            10.9
#> -----------------
#> 
#> 
#> arm=B
#> 
#> Analysis Variable : aval
#> 
#> N            Mean
#> -----------------
#> 4            10.6
#> -----------------
```

### The ODS tables

`res$ods` holds the ODS tables of a result, in output order.
`names(res$ods)` lists their table names, and `res$ods[[1]]` takes the
first table’s data (or `res$ods[["Summary"]]` by name) as a data frame
of the raw values (numbers unformatted):

``` r
names(res$ods)
#> [1] "Summary"
tab <- res$ods[[1]]
tab
#> # A tibble: 4 × 8
#>   arm         week  NObs aval_N aval_Mean aval_StdDev aval_Min aval_Max
#>   <chr>      <dbl> <dbl>  <dbl>     <dbl>       <dbl>    <dbl>    <dbl>
#> 1 "A       "     0     2      2       9.9       0.424      9.6     10.2
#> 2 "A       "     4     2      2      12.0       0.212     11.8     12.1
#> 3 "B       "     0     2      2      11.1       0.283     10.9     11.3
#> 4 "B       "     4     2      2      10.1       0.424      9.8     10.4
```

### ODS OUTPUT: the table as a data set

`ODS OUTPUT Summary=<data set>;` before the PROC MEANS step writes the
Summary table to WORK. The log has the usual data set NOTE:

``` r
res_out <- sas_run(
  "
data trial;
  input arm $ aval;
  datalines;
A 10.2
A 11.8
B 10.9
B 10.4
;
run;
ods output Summary=stats;
proc means data=trial n mean;
  class arm;
  var aval;
run;
"
)
sas_log(res_out, echo = FALSE)
#> NOTE: The data set WORK.TRIAL has 4 observations and 2 variables.
#> NOTE: The data set WORK.STATS has 2 observations and 4 variables.
#> NOTE: There were 4 observations read from the data set WORK.TRIAL.
#> NOTE: The PROCEDURE MEANS printed page 1.
res_out$work$stats
#> # A tibble: 2 × 4
#>   arm    NObs aval_N aval_Mean
#>   <chr> <dbl>  <dbl>     <dbl>
#> 1 A         2      2      11  
#> 2 B         2      2      10.6
```

## Run the step in a session

The translation of a program writes each PROC MEANS step as one call of
`sas_proc_step()`, and `sas_run()` runs that same call. Inside it is the
call of the procedure, `sas_proc_means()`. It is written as for a data
frame, except that `data` names a data set of the session.

The parts of the PROC MEANS step map to arguments of `sas_proc_means()`:

| SAS                                 | R argument | Example                                                |
| ----------------------------------- | ---------- | ------------------------------------------------------ |
| `DATA=`                             | `data`     | `data = "trial"`                                       |
| other options of the PROC statement | `options`  | `options = sas_means_options(maxdec = 2, nway = TRUE)` |
| statistic keywords                  | `stats`    | `stats = c(n, mean, std)`                              |
| CLASS statement                     | `class`    | `class = c(arm, week)`                                 |
| VAR statement                       | `var`      | `var = aval`                                           |
| FORMAT statement                    | `format`   | `format = c(aval = "8.2")`                             |
| OUTPUT statement                    | `output`   | `output = sas_means_output(out = "m", mean = mval)`    |

  - `options` also takes a plain list, such as `list(maxdec = 2)`.
  - Each statement is an argument named after it. Variable names are
    written bare, as in `class = c(arm, week)`.
  - In `sas_means_output()`, each statistic is named by its keyword. A
    named vector renames the output variable of one analysis variable:
    `std = c(sd_aval = aval)`.

For the step of the program above, the translation writes this call.
Here it runs in a session of your own:

``` r
s <- sas_session(work = list(trial = res$work$trial))

s |>
  sas_proc_step(
    sas_proc_means(
      data = "trial",
      options = sas_means_options(maxdec = 2),
      stats = c(n, mean, std, min, max),
      class = c(arm, week),
      var = aval
    )
  )

cat(sas_ods_listing(s), sep = "\n")
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#>                                    Analysis Variable : aval
#> 
#>                          N
#> arm            week    Obs    N            Mean         Std Dev         Minimum         Maximum
#> -----------------------------------------------------------------------------------------------
#> A                 0      2    2            9.90            0.42            9.60           10.20
#> 
#>                   4      2    2           11.95            0.21           11.80           12.10
#> 
#> B                 0      2    2           11.10            0.28           10.90           11.30
#> 
#>                   4      2    2           10.10            0.42            9.80           10.40
#> -----------------------------------------------------------------------------------------------
```

The translation also passes the SAS text of the step as `.sas_src`;
`sas_script(res)` shows the whole translated program.

The step:

  - reads the data set from the session, with the NOTE in the log;
  - gives it to the procedure with the labels, formats and lengths of
    the session;
  - uses the session’s settings (LINESIZE, user formats, titles);
  - writes the listing, the log and the OUTPUT data sets of the session.

`sas_proc_summary()` takes the same arguments. PROC SUMMARY writes no
table unless `options = sas_means_options(print = TRUE)`.

## Run the procedure on a data frame

Called on its own, `sas_proc_means()` runs the step on a data frame,
without a session. It returns the result of the step as a value. The
step is built and computed as the step of a program, so the table is the
one the program gives.

``` r
trial <- res$work$trial

m <- trial |>
  sas_proc_means(
    options = sas_means_options(maxdec = 2),
    stats = c(n, mean),
    class = arm,
    var = aval
  )
m
```

[Procedures](https://kaipingyang.github.io/sasonr/articles/procedures.md)
explains how a result prints and how to take its parts: the log, the
listing, the HTML document, the tables and the output data sets. For
PROC MEANS:

  - `as_tibble()` and `tidy()` give the Summary table as the data set of
    `ODS OUTPUT Summary=`;
  - `res@out` gives the data set of an OUTPUT statement.

The ODS OUTPUT data set of a step with MAXDEC= is not supported yet: for
`m` `as_tibble()` stops with an “unsupported” error. The same step
without MAXDEC= has it:

``` r
cat(sas_ods_listing(m), sep = "\n")
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#>    Analysis Variable : aval
#> 
#>          N
#> arm    Obs    N            Mean
#> -------------------------------
#> A        4    4           10.93
#> 
#> B        4    4           10.60
#> -------------------------------
m2 <- trial |> sas_proc_means(stats = c(n, mean), class = arm, var = aval)
tibble::as_tibble(m2)
#> # A tibble: 2 × 4
#>   arm    NObs aval_N aval_Mean
#>   <chr> <dbl>  <dbl>     <dbl>
#> 1 A         4      4      10.9
#> 2 B         4      4      10.6
```

### The OUTPUT data set

`as_tibble()` is the Summary table: one row per combination of CLASS
levels in that table. The other combinations of the CLASS variables are
in the data set of OUTPUT OUT=, one row per `_TYPE_`, including the
overall row with `_TYPE_` 0. `res@out` returns it:

``` r
mo <- trial |>
  sas_proc_means(
    stats = c(n, mean),
    class = arm,
    var = aval,
    output = sas_means_output(out = "stats", mean = m_aval)
  )
tibble::as_tibble(mo)
#> # A tibble: 2 × 4
#>   arm    NObs aval_N aval_Mean
#>   <chr> <dbl>  <dbl>     <dbl>
#> 1 A         4      4      10.9
#> 2 B         4      4      10.6
mo@out$stats
#> # A tibble: 3 × 4
#>   arm   `_TYPE_` `_FREQ_` m_aval
#>   <chr>    <dbl>    <dbl>  <dbl>
#> 1 ""           0        8   10.8
#> 2 "A"          1        4   10.9
#> 3 "B"          1        4   10.6
```

### PROC SUMMARY and NOPRINT

With PROC SUMMARY (or NOPRINT) the result has no printed output and
prints as one line:

``` r
st <- trial |>
  sas_proc_summary(
    options = sas_means_options(nway = TRUE),
    class = arm,
    var = aval,
    output = sas_means_output(out = "stats", mean = m_aval, std = sd_aval)
  )
st
#> <sasonr procedure result: 0 ODS tables, 1 output data set (STATS), 0 messages, no listing>
st@out$stats
#> # A tibble: 2 × 5
#>   arm   `_TYPE_` `_FREQ_` m_aval sd_aval
#>   <chr>    <dbl>    <dbl>  <dbl>   <dbl>
#> 1 A            1        4   10.9   1.21 
#> 2 B            1        4   10.6   0.648
```

## What fails loud

sasonr stops with a `sasonr_unsupported` condition, naming the SAS line,
for output requests it does not implement:

  - ODS HTML options other than `FILE=` and `STYLE=HTMLBlue`;
  - `ODS OUTPUT` with MATCH\_ALL, PERSIST= or BY groups;
  - the ODS actions (CLOSE, SELECT, EXCLUDE, …);
  - FOOTNOTE statements in the HTML document.
