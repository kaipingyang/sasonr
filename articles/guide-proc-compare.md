# PROC COMPARE

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC COMPARE compares two data sets, BASE= and COMPARE=:

  - it matches their observations, by position or by the variables of
    the ID statement;
  - it compares the values of the variables they have in common;
  - it prints a report of the differences;
  - it sets the macro variable SYSINFO to a return code (0 when the data
    sets are equal).

With OUT= and OUTSTATS= it writes the differences and summary statistics
to data sets. It is the usual tool of double programming: two programs
build the same data set, and PROC COMPARE checks that they agree.

sasonr runs a PROC COMPARE step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on two data frames, with `sas_proc_compare()`.

## Run a SAS program

``` r
res <- sas_run(
  "
options nocenter;
data prod;
  input id usubjid $ visit aval;
  datalines;
1 S01 1 120
2 S01 2 118
3 S02 1 131
4 S02 2 127
;
run;
data qc;
  input id usubjid $ visit aval;
  datalines;
1 S01 1 120
2 S01 2 118
3 S02 1 131
4 S02 2 129
;
run;
title 'QC of the vital signs data set';
proc compare base=prod compare=qc out=diffs outnoequal;
  id id;
run;
%put SYSINFO=&sysinfo;
"
)
cat(sas_ods_listing(res), sep = "\n")
#> QC of the vital signs data set
#> 
#> The COMPARE Procedure
#> Comparison of WORK.PROD with WORK.QC
#> (Method=EXACT)
#> 
#> Data Set Summary
#> 
#> Dataset             Created          Modified  NVar    NObs
#> 
#> WORK.PROD  02JAN27:06:02:09  02JAN27:06:02:09     4       4
#> WORK.QC    02JAN27:06:02:09  02JAN27:06:02:09     4       4
#> 
#> 
#> Variables Summary
#> 
#> Number of Variables in Common: 4.
#> Number of ID Variables: 1.
#> 
#> 
#> Observation Summary
#> 
#> Observation      Base  Compare  ID
#> 
#> First Obs           1        1  id=1
#> First Unequal       4        4  id=4
#> Last  Unequal       4        4  id=4
#> Last  Obs           4        4  id=4
#> 
#> Number of Observations in Common: 4.
#> Total Number of Observations Read from WORK.PROD: 4.
#> Total Number of Observations Read from WORK.QC: 4.
#> 
#> Number of Observations with Some Compared Variables Unequal: 1.
#> Number of Observations with All Compared Variables Equal: 3.
#> 
#> 
#> Values Comparison Summary
#> 
#> Number of Variables Compared with All Observations Equal: 2.
#> Number of Variables Compared with Some Observations Unequal: 1.
#> Total Number of Values which Compare Unequal: 1.
#> Maximum Difference: 2.
#> 
#> 
#> Variables with Unequal Values
#> 
#> Variable  Type  Len  Ndif   MaxDif
#> 
#> aval      NUM     8     1    2.000
#> 
#> 
#> 
#> Value Comparison Results for Variables
#> 
#> _________________________________________________________
#>           ||       Base    Compare
#>       id  ||       aval       aval      Diff.     % Diff
#>  _______  ||  _________  _________  _________  _________
#>           ||
#>        4  ||   127.0000   129.0000     2.0000     1.5748
#> _________________________________________________________
res$work$diffs
#> # A tibble: 1 × 6
#>   `_TYPE_` `_OBS_`    id usubjid  visit  aval
#>   <chr>      <dbl> <dbl> <chr>    <dbl> <dbl>
#> 1 DIF            4     4 ........   NaN     2
grep("SYSINFO=", res$log, value = TRUE)
#> [1] "25         %put SYSINFO=&sysinfo;" "SYSINFO=4096"
```

SYSINFO 4096 says that some values compare unequal.

## Run the step in a session

The translation of a program writes each PROC COMPARE step as one call
of `sas_proc_step()`, and `sas_run()` runs that same call. Inside it is
the call of the procedure, `sas_proc_compare()`. It is written as for
data frames, except that `base` and `compare` name data sets of the
session.

The parts of the step map to arguments of `sas_proc_compare()`:

| SAS                                 | R argument | Example                                                                                   |
| ----------------------------------- | ---------- | ----------------------------------------------------------------------------------------- |
| `BASE=`                             | `base`     | `base = "prod"`                                                                           |
| `COMPARE=`                          | `compare`  | `compare = "qc"`                                                                          |
| `OUT=`                              | `out`      | `out = "diffs"`                                                                           |
| `OUTSTATS=`                         | `outstats` | `outstats = "stats"`                                                                      |
| other options of the PROC statement | `options`  | `options = sas_compare_options(outnoequal = TRUE, method = "absolute", criterion = 0.01)` |
| ID statement                        | `id`       | `id = id`                                                                                 |
| BY statement                        | `by`       | `by = usubjid`                                                                            |
| VAR statement                       | `var`      | `var = aval`                                                                              |
| WITH statement                      | `with`     | `with = aval2`                                                                            |

`options` also takes a plain list, such as `list(brief = TRUE)`.

For the step of the program above, the translation writes this call.
Here it runs in a session of your own:

``` r
s <- sas_session(work = list(prod = res$work$prod, qc = res$work$qc))

s |>
  sas_proc_step(
    sas_proc_compare(
      base = "prod",
      compare = "qc",
      out = "diffs",
      options = sas_compare_options(outnoequal = TRUE),
      id = id
    )
  )

sas_work(s)$diffs
#> # A tibble: 1 × 6
#>   `_TYPE_` `_OBS_`    id usubjid visit  aval
#>   <chr>      <dbl> <dbl> <chr>   <dbl> <dbl>
#> 1 DIF            4     4 ...       NaN     2
```

A data set sorted by PROC SORT is compared as it is:

``` r
s |> sas_proc_step(sas_proc_sort(data = "qc", out = "qcs", by = id))

s |>
  sas_proc_step(
    sas_proc_compare(
      base = "prod",
      compare = "qcs",
      options = sas_compare_options(brief = TRUE),
      id = id
    )
  )

cat(sas_ods_listing(s), sep = "\n")
#> The sasonr System
#> 
#> The COMPARE Procedure
#> Comparison of WORK.PROD with WORK.QC
#> (Method=EXACT)
#> 
#> Data Set Summary
#> 
#> Dataset             Created          Modified  NVar    NObs
#> 
#> WORK.PROD  02JAN27:06:02:09  02JAN27:06:02:09     4       4
#> WORK.QC    02JAN27:06:02:09  02JAN27:06:02:09     4       4
#> 
#> 
#> Variables Summary
#> 
#> Number of Variables in Common: 4.
#> Number of ID Variables: 1.
#> 
#> 
#> Observation Summary
#> 
#> Observation      Base  Compare  ID
#> 
#> First Obs           1        1  id=1
#> First Unequal       4        4  id=4
#> Last  Unequal       4        4  id=4
#> Last  Obs           4        4  id=4
#> 
#> Number of Observations in Common: 4.
#> Total Number of Observations Read from WORK.PROD: 4.
#> Total Number of Observations Read from WORK.QC: 4.
#> 
#> Number of Observations with Some Compared Variables Unequal: 1.
#> Number of Observations with All Compared Variables Equal: 3.
#> 
#> 
#> Values Comparison Summary
#> 
#> Number of Variables Compared with All Observations Equal: 2.
#> Number of Variables Compared with Some Observations Unequal: 1.
#> Total Number of Values which Compare Unequal: 1.
#> Maximum Difference: 2.
#> 
#> 
#> Variables with Unequal Values
#> 
#> Variable  Type  Len  Ndif   MaxDif
#> 
#> aval      NUM     8     1    2.000
#> 
#> 
#> 
#> Value Comparison Results for Variables
#> 
#> _________________________________________________________
#>           ||       Base    Compare
#>       id  ||       aval       aval      Diff.     % Diff
#>  _______  ||  _________  _________  _________  _________
#>           ||
#>        4  ||   127.0000   129.0000     2.0000     1.5748
#> _________________________________________________________
#> 
#> The sasonr System
#> 
#> The COMPARE Procedure
#> Comparison of WORK.PROD with WORK.QCS
#> (Method=EXACT)
#> 
#> NOTE: Values of the following 1 variables compare unequal: aval
#> 
#> 
#> Value Comparison Results for Variables
#> 
#> _________________________________________________________
#>           ||       Base    Compare
#>       id  ||       aval       aval      Diff.     % Diff
#>  _______  ||  _________  _________  _________  _________
#>           ||
#>        4  ||   127.0000   129.0000     2.0000     1.5748
#> _________________________________________________________
sas_macro_vars(s, "automatic")$sysinfo
#> [1] "4096"
```

The step:

  - reads both data sets from the session;
  - gives them to the procedure with the labels, formats and lengths of
    the session;
  - uses the session’s settings (LINESIZE, user formats, titles);
  - writes the listing, the log, the output data sets and SYSINFO of the
    session.

## Run the procedure on data frames

Called on its own, `sas_proc_compare()` compares two data frames,
without a session. It returns the result of the step as a value. The
step is built and computed as the step of a program. The data frames are
compared as data sets named after the variables they were given as.

Nothing is printed when the result is made; printing it shows the
listing.

``` r
prod <- res$work$prod
qc <- res$work$qc

cmp <- prod |>
  sas_proc_compare(
    compare = qc,
    id = id,
    out = "diffs",
    options = sas_compare_options(
      outnoequal = TRUE,
      outbase = TRUE,
      outcomp = TRUE,
      outdif = TRUE
    )
  )
cmp
#> The sasonr System
#> 
#> The COMPARE Procedure
#> Comparison of WORK.PROD with WORK.QC
#> (Method=EXACT)
#> 
#> Data Set Summary
#> 
#> Dataset             Created          Modified  NVar    NObs
#> 
#> WORK.PROD  02JAN27:06:02:10  02JAN27:06:02:10     4       4
#> WORK.QC    02JAN27:06:02:10  02JAN27:06:02:10     4       4
#> 
#> 
#> Variables Summary
#> 
#> Number of Variables in Common: 4.
#> Number of ID Variables: 1.
#> 
#> 
#> Observation Summary
#> 
#> Observation      Base  Compare  ID
#> 
#> First Obs           1        1  id=1
#> First Unequal       4        4  id=4
#> Last  Unequal       4        4  id=4
#> Last  Obs           4        4  id=4
#> 
#> Number of Observations in Common: 4.
#> Total Number of Observations Read from WORK.PROD: 4.
#> Total Number of Observations Read from WORK.QC: 4.
#> 
#> Number of Observations with Some Compared Variables Unequal: 1.
#> Number of Observations with All Compared Variables Equal: 3.
#> 
#> 
#> Values Comparison Summary
#> 
#> Number of Variables Compared with All Observations Equal: 2.
#> Number of Variables Compared with Some Observations Unequal: 1.
#> Total Number of Values which Compare Unequal: 1.
#> Maximum Difference: 2.
#> 
#> 
#> Variables with Unequal Values
#> 
#> Variable  Type  Len  Ndif   MaxDif
#> 
#> aval      NUM     8     1    2.000
#> 
#> 
#> 
#> Value Comparison Results for Variables
#> 
#> _________________________________________________________
#>           ||       Base    Compare
#>       id  ||       aval       aval      Diff.     % Diff
#>  _______  ||  _________  _________  _________  _________
#>           ||
#>        4  ||   127.0000   129.0000     2.0000     1.5748
#> _________________________________________________________
```

The settings are an argument; here they are the default ones, with no
TITLE line.

### The parts of the result

[Procedures](https://kaipingyang.github.io/sasonr/articles/procedures.md)
explains how a result prints and how to take its parts. For PROC
COMPARE:

  - `res@out` gives the data set of OUT=;
  - `cmp$macro$sysinfo$value` is the return code.

<!-- end list -->

``` r
cmp@out$diffs
#> # A tibble: 3 × 6
#>   `_TYPE_` `_OBS_`    id usubjid visit  aval
#>   <chr>      <dbl> <dbl> <chr>   <dbl> <dbl>
#> 1 BASE           4     4 S02         2   127
#> 2 COMPARE        4     4 S02         2   129
#> 3 DIF            4     4 ...       NaN     2
cmp$macro$sysinfo$value
#> [1] "4096"
cmp$call
#> sas_proc_compare(base = prod, compare = qc, id = id, out = "diffs", 
#>     options = sas_compare_options(outnoequal = TRUE, outbase = TRUE, 
#>         outcomp = TRUE, outdif = TRUE))
```

### A criterion

A criterion turns small differences into equal values:

``` r
near <- prod |>
  sas_proc_compare(
    compare = qc,
    id = id,
    options = sas_compare_options(method = "absolute", criterion = 5)
  )
near$macro$sysinfo$value
#> [1] "0"
```

## What fails loud

These stop with a `sasonr_unsupported` condition:

  - options of the PROC statement that are not arguments of
    `sas_compare_options()` (ALLSTATS, TRANSPOSE, FUZZ=, …);
  - data set options on COMPARE=;
  - statements other than ID, BY, VAR and WITH;
  - report layouts that are not implemented;
  - `sas_ods_html()`, because the ODS tables of PROC COMPARE have no
    HTML view yet.

<!-- end list -->

``` r
tryCatch(sas_ods_html(cmp), sasonr_unsupported = conditionMessage)
#> [1] "Unsupported: the HTML output of PROC COMPARE"
```
