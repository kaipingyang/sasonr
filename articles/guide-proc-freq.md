# PROC FREQ

``` r
library(sasonr)
```

PROC FREQ counts the values of variables:

  - one-way tables, with percentages and cumulative columns;
  - two-way tables, with row and column percentages;
  - the chi-square tests of a two-way table.

sasonr runs a PROC FREQ step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on a data frame, with `sas_proc_freq()`.

## Run a SAS program

All examples in this section use the same DATA step:

``` r
prog <- "
data ae;
  input subj $ arm $ sev $;
  datalines;
S01 A MILD
S02 A MILD
S03 A SEVERE
S04 B MILD
S05 B MODERATE
S06 B SEVERE
S07 B SEVERE
;
run;
"
```

### One-way tables

``` r
res <- sas_run(paste(prog, "proc freq data=ae; tables sev; run;"))
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> The FREQ Procedure
#> 
#>                                      Cumulative    Cumulative
#> sev         Frequency     Percent     Frequency      Percent
#> -------------------------------------------------------------
#> MILD               3       42.86             3        42.86
#> MODERATE           1       14.29             4        57.14
#> SEVERE             3       42.86             7       100.00
```

### Two-way tables

``` r
res <- sas_run(paste(prog, "proc freq data=ae; tables arm*sev; run;"))
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> The FREQ Procedure
#> 
#> Table of arm by sev
#> 
#> arm       sev
#> Frequency|
#> Percent  |
#> Row Pct  |
#> Col Pct  |MILD    |MODERATE|SEVERE  |  Total
#> ---------+--------+--------+--------+
#> A        |      2 |      0 |      1 |      3
#>          |  28.57 |   0.00 |  14.29 |  42.86
#>          |  66.67 |   0.00 |  33.33 |
#>          |  66.67 |   0.00 |  33.33 |
#> ---------+--------+--------+--------+
#> B        |      1 |      1 |      2 |      4
#>          |  14.29 |  14.29 |  28.57 |  57.14
#>          |  25.00 |  25.00 |  50.00 |
#>          |  33.33 | 100.00 |  66.67 |
#> ---------+--------+--------+--------+
#> Total           3        1        3        7
#>             42.86    14.29    42.86   100.00
```

### The HTML document

`sas_ods_html()` writes the tables of a result as an HTML document, in
the blue-and-grey style of the HTML destination. `CHISQ` adds the
chi-square tests of a two-way table:

``` r
res <- sas_run(paste(prog, "proc freq data=ae; tables arm*sev / chisq; run;"))
```

### OUT= data sets

`OUT=` on the TABLES statement writes the counts and percentages as a
data set:

``` r
res <- sas_run(paste(
  prog,
  "proc freq data=ae noprint; tables arm*sev / out=counts; run;"
))
res$work$counts
#> # A tibble: 5 × 4
#>   arm   sev      COUNT PERCENT
#>   <chr> <chr>    <dbl>   <dbl>
#> 1 A     MILD         2    28.6
#> 2 A     SEVERE       1    14.3
#> 3 B     MILD         1    14.3
#> 4 B     MODERATE     1    14.3
#> 5 B     SEVERE       2    28.6
```

## Run the step in a session

The translation of a program writes each PROC FREQ step as one call of
`sas_proc_step()`, and `sas_run()` runs that same call. Inside it is the
call of the procedure, `sas_proc_freq()`. It is written as for a data
frame, except that `data` names a data set of the session.

The parts of the step map to arguments of `sas_proc_freq()`:

| SAS                                 | R argument | Example                                                      |
| ----------------------------------- | ---------- | ------------------------------------------------------------ |
| `DATA=`                             | `data`     | `data = "ae"`                                                |
| other options of the PROC statement | `options`  | `options = sas_freq_options(order = "freq", nlevels = TRUE)` |
| TABLES statement                    | `tables`   | `tables = sas_freq_tables("arm*sev / chisq")`                |
| EXACT statement                     | `exact`    | `exact = sas_freq_exact(fisher)`                             |
| BY statement                        | `by`       | `by = arm`                                                   |
| WEIGHT statement                    | `weight`   | `weight = count`                                             |
| WHERE statement                     | `where`    | `where = sas_expr("arm = 'A'")`                              |
| FORMAT statement                    | `format`   | named vector                                                 |
| LABEL statement                     | `label`    | named vector                                                 |

  - `options` also takes a plain list, such as `list(order = "freq")`.
  - `sas_freq_tables()` checks its text with the TABLES parser. A
    request the parser does not accept fails at the call, not inside the
    procedure.

Take this program:

``` r
res_call <- sas_run(
  "
data ae;
  input arm $ sev $;
  datalines;
A MILD
A SEVERE
B MILD
B MILD
;
run;
proc freq data=ae order=freq;
  tables arm*sev / chisq;
  exact fisher;
run;
"
)
```

For its PROC FREQ step, the translation writes this call. Here it runs
in a session of your own:

``` r
s <- sas_session(work = list(ae = res_call$work$ae))

s |>
  sas_proc_step(
    sas_proc_freq(
      data = "ae",
      options = sas_freq_options(order = "freq"),
      tables = sas_freq_tables("arm*sev / chisq"),
      exact = sas_freq_exact(fisher)
    )
  )

cat(head(sas_ods_listing(s), 24), sep = "\n")
#> The sasonr System
#> 
#> The FREQ Procedure
#> 
#> Table of arm by sev
#> 
#> arm       sev
#> Frequency|
#> Percent  |
#> Row Pct  |
#> Col Pct  |MILD    |SEVERE  |  Total
#> ---------+--------+--------+
#> A        |      1 |      1 |      2
#>          |  25.00 |  25.00 |  50.00
#>          |  50.00 |  50.00 |
#>          |  33.33 | 100.00 |
#> ---------+--------+--------+
#> B        |      2 |      0 |      2
#>          |  50.00 |   0.00 |  50.00
#>          | 100.00 |   0.00 |
#>          |  66.67 |   0.00 |
#> ---------+--------+--------+
#> Total           3        1        4
#>             75.00    25.00   100.00
```

The step:

  - reads the data set from the session, with the NOTE in the log;
  - gives it to the procedure with the labels, formats and lengths of
    the session;
  - uses the session’s settings (LINESIZE, user formats, titles);
  - writes the listing, the log and the OUT= data sets of the session.

## Run the procedure on a data frame

Called on its own, `sas_proc_freq()` runs the step on a data frame,
without a session. It returns the result of the step as a value. The
step is built and computed as the step of a program, so the tables are
the ones the program gives.

Nothing is printed when the result is made; printing it shows the
output. In a document such as this page that is the HTML document;
`options(sasonr.print = "listing")` chooses the listing.

``` r
ae <- data.frame(
  arm = c("A", "A", "A", "B", "B", "B", "B"),
  sev = c("MILD", "MILD", "SEVERE", "MILD", "MODERATE", "SEVERE", "SEVERE")
)

f <- ae |> sas_proc_freq(tables = sas_freq_tables("sev"))
f
```

`sas_ods_listing()` gives the listing of the same result, without page
numbers (the TITLE lines of its settings, none here, would head each
page):

``` r
cat(sas_ods_listing(f), sep = "\n")
#> The sasonr System
#> 
#> The FREQ Procedure
#> 
#>                                      Cumulative    Cumulative
#> sev         Frequency     Percent     Frequency      Percent
#> -------------------------------------------------------------
#> MILD               3       42.86             3        42.86
#> MODERATE           1       14.29             4        57.14
#> SEVERE             3       42.86             7       100.00
```

### The parts of the result

[Procedures](https://kaipingyang.github.io/sasonr/articles/procedures.md)
explains how a result prints and how to take its parts. For PROC FREQ:

  - `res@out` gives the data set of an OUT= option;
  - `generics::glance()` gives one row of facts about the step.

`sas_ods_output()`, `as_tibble()` and `tidy()` give the tables as the
data sets of the ODS OUTPUT statement. These data sets are not available
for the PROC FREQ tables yet, so the three functions stop with an
“unsupported” error. The listing and `sas_ods_html()` show the tables.

``` r
f2 <- ae |> sas_proc_freq(tables = sas_freq_tables("arm*sev / chisq"))
generics::glance(f2)
#> # A tibble: 1 × 10
#>   procedure obs_read obs_used obs_excluded by_groups status syserr tables
#>   <chr>        <int>    <int>        <int>     <int> <chr>  <chr>   <int>
#> 1 FREQ             7        7            0        NA ok     NA          2
#> # ℹ 2 more variables: output_data_sets <int>, messages <int>
```

### Statistics tables under strict mode

The statistics tables (ChiSq, CMH and the others) hold their values at
full precision. Those values are not all supported in their last bits
yet.

  - Under strict mode (the default), `sas_ods_output()`, `as_tibble()`
    and `tidy()` stop with an error naming the table.
  - The listing and `sas_ods_html()` show them at their printed
    precision.

### NOPRINT and OUT= data sets

With NOPRINT the result has no printed output and prints as one line.
`res@out` returns the OUT= data set:

``` r
f3 <- ae |>
  sas_proc_freq(
    options = sas_freq_options(noprint = TRUE),
    tables = sas_freq_tables("arm*sev / out=counts")
  )
f3
#> <sasonr procedure result: 0 ODS tables, 1 output data set (COUNTS), 0 messages, no listing>
f3@out$counts
#> # A tibble: 5 × 4
#>   arm   sev      COUNT PERCENT
#>   <chr> <chr>    <dbl>   <dbl>
#> 1 A     MILD         2    28.6
#> 2 A     SEVERE       1    14.3
#> 3 B     MILD         1    14.3
#> 4 B     MODERATE     1    14.3
#> 5 B     SEVERE       2    28.6
```

## Limits

Some PROC FREQ output is in the listing but not yet an ODS table, such
as the exact chi-square tests (`EXACT CHISQ`). For such a result:

  - `as_tibble()`, `sas_ods_output()` and `sas_ods_html()` stop with an
    error instead of leaving that output out;
  - printing shows the listing.
