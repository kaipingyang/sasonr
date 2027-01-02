# PROC CONTENTS

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC CONTENTS describes a data set:

  - its attributes (the number of observations and variables, the label,
    the sort information);
  - its variables, with their type, length, format, informat and label.

With `OUT=` it writes that description to a data set, one observation
per variable.

sasonr runs a PROC CONTENTS step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on a data frame, with `sas_proc_contents()`.

## Run a SAS program

The program below creates a data set, describes it, and writes the
description of its variables to the data set `meta`:

``` r
prog <- "
options nocenter;
data adsl(label = 'Subject level');
  length subj $ 6;
  input subj $ age trt $;
  label age = 'Age (years)';
  format age 3.;
  datalines;
S01 34 A
S02 41 B
;
run;
proc contents data=adsl;
run;
proc contents data=adsl varnum out=meta noprint;
run;
"
res <- sas_run(prog)
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> The CONTENTS Procedure
#> 
#> Data Set Name        WORK.ADSL                                                Observations          2
#> Member Type          DATA                                                     Variables             3
#> Engine               V9                                                       Indexes               0
#> Created              01/02/2027 06:02:15                                      Observation Length    24
#> Last Modified        01/02/2027 06:02:15                                      Deleted Observations  0
#> Protection                                                                    Compressed            NO
#> Data Set Type                                                                 Sorted                NO
#> Label                Subject level                                                                  
#> Data Representation  SOLARIS_X86_64, LINUX_X86_64, ALPHA_TRU64, LINUX_IA64
#> Encoding             utf-8  Unicode (UTF-8)
#> 
#> 
#>      Alphabetic List of Variables and Attributes
#> 
#> #    Variable    Type    Len    Format    Label
#> 
#> 2    age         Num       8    3.        Age (years)
#> 1    subj        Char      6
#> 3    trt         Char      8
res$work$meta[, c("NAME", "TYPE", "LENGTH", "VARNUM", "LABEL", "FORMAT")]
#> # A tibble: 3 × 6
#>   NAME   TYPE LENGTH VARNUM LABEL         FORMAT
#>   <chr> <dbl>  <dbl>  <dbl> <chr>         <chr> 
#> 1 age       1      8      2 "Age (years)" ""    
#> 2 subj      2      6      1 ""            ""    
#> 3 trt       2      8      3 ""            ""
```

The listing shows when the data set was created and last modified; the
`CRDATE` and `MODATE` variables of `OUT=` hold the same times.

## Run the step in a session

The translation of a program writes each PROC CONTENTS step as one call
of `sas_proc_step()`, and `sas_run()` runs that same call. Inside it is
the call of the procedure, `sas_proc_contents()`. It is written as for a
data frame, except that `data` names a data set of the session.

The parts of the step map to arguments of `sas_proc_contents()`:

| SAS                                 | R argument | Example                                         |
| ----------------------------------- | ---------- | ----------------------------------------------- |
| `DATA=`                             | `data`     | `data = "adsl"`                                 |
| `OUT=`                              | `out`      | `out = "meta"`                                  |
| other options of the PROC statement | `options`  | `options = sas_contents_options(varnum = TRUE)` |

PROC CONTENTS has no statements. `options` also takes a plain list, such
as `list(noprint = TRUE)`.

For the second step of the program, the translation writes this call.
Here it runs in a session of your own:

``` r
s <- sas_session()
invisible(sas_run(prog, session = s))

s |>
  sas_proc_step(
    sas_proc_contents(
      data = "adsl",
      out = "meta",
      options = sas_contents_options(varnum = TRUE, noprint = TRUE)
    )
  )

sas_work(s)$meta[, c("NAME", "TYPE", "LENGTH", "VARNUM")]
#> # A tibble: 3 × 4
#>   NAME   TYPE LENGTH VARNUM
#>   <chr> <dbl>  <dbl>  <dbl>
#> 1 age       1      8      2
#> 2 subj      2      6      1
#> 3 trt       2      8      3
```

The step:

  - describes the data set of the session, with the labels, formats,
    lengths and sort information the session holds;
  - uses the session’s settings (LINESIZE, titles);
  - writes the listing, the log and the OUT= data set of the session.

A sorted data set shows its sort information. With SHORT, the variables
are one list of names:

``` r
s |>
  sas_proc_step(sas_proc_sort(data = "adsl", out = "bytrt", by = c(trt, desc(age))))

s |>
  sas_proc_step(
    sas_proc_contents(
      data = "bytrt",
      options = sas_contents_options(short = TRUE)
    )
  )

cat(tail(sas_ods_listing(s), 12), sep = "\n")
#> 
#> The CONTENTS Procedure
#> 
#> Alphabetic List of Variables for WORK.BYTRT
#> 
#> age subj trt
#> 
#>         Sort Information
#> 
#> Sortedby       trt DESCENDING age
#> Validated      YES
#> Character Set  ASCII
```

## Run the procedure on a data frame

Called on its own, `sas_proc_contents()` describes a data frame, without
a session. It returns the result of the step as a value.

The data frame is described as the data set `WORK.<name>`, where
`<name>` is the name of the variable that holds it. Its columns become
the variables:

| Data frame                                           | PROC CONTENTS                               |
| ---------------------------------------------------- | ------------------------------------------- |
| column name, column order                            | Variable, `#` (creation order)              |
| character column                                     | type Char                                   |
| numeric column (Date, POSIXct and hms are converted) | type Num                                    |
| `sasonr.length` attribute                            | Len (else the longest value in bytes, or 8) |
| `format.sas` attribute (haven)                       | Format                                      |
| informat (haven `meta()`, else `sasonr.informat`)    | Informat                                    |
| Date, POSIXct, hms column                            | Format DATE9., DATETIME19., TIME8.          |
| `label` attribute of a column                        | Label                                       |
| `label` attribute of the data frame                  | data set Label                              |
| number of rows                                       | Observations                                |

Created and Last Modified are the time the procedure runs, when the data
frame becomes a WORK data set.

Nothing is printed when the result is made; printing it shows the
output. This page chooses the listing with `options(sasonr.print =
"listing")`.

``` r
options(sasonr.print = "listing")

adsl <- data.frame(
  subj = c("S01", "S02"),
  age = c(34, 41),
  visit = as.Date(c("2024-01-15", "2024-02-03"))
)
attr(adsl$age, "label") <- "Age (years)"

cont <- adsl |>
  sas_proc_contents(
    options = sas_contents_options(varnum = TRUE),
    .settings = sas_settings(titles = "Subject data")
  )
cont
#> Subject data
#> 
#> The CONTENTS Procedure
#> 
#> Data Set Name        WORK.ADSL                                                Observations          2
#> Member Type          DATA                                                     Variables             3
#> Engine               V9                                                       Indexes               0
#> Created              01/02/2027 06:02:16                                      Observation Length    24
#> Last Modified        01/02/2027 06:02:16                                      Deleted Observations  0
#> Protection                                                                    Compressed            NO
#> Data Set Type                                                                 Sorted                NO
#> Label                                                                                               
#> Data Representation  SOLARIS_X86_64, LINUX_X86_64, ALPHA_TRU64, LINUX_IA64
#> Encoding             utf-8  Unicode (UTF-8)
#> 
#> 
#>              Variables in Creation Order
#> 
#> #    Variable    Type    Len    Format    Label
#> 
#> 1    subj        Char      3
#> 2    age         Num       8              Age (years)
#> 3    visit       Num       8    DATE9.
```

The settings are an argument. Here they give the TITLE line, which heads
the listing, as in a session.

### The parts of the result

  - `res@out`: the OUT= data set, with the label and length of each
    variable as column attributes;
  - `sas_ods_listing()`: the listing;
  - `sas_log()`: the messages;
  - `cont$call`: the call.

The ODS tables of PROC CONTENTS are not available: `res@ods`,
`as_tibble()` and `sas_ods_html()` stop with an error. The listing and
the OUT= data set are there:

``` r
meta <- adsl |>
  sas_proc_contents(
    out = "meta",
    options = sas_contents_options(noprint = TRUE)
  )
meta
#> <sasonr procedure result: 0 ODS tables, 1 output data set (META), 0 messages, no listing>
meta@out$meta[, c("NAME", "TYPE", "LENGTH", "FORMAT", "LABEL")]
#> # A tibble: 3 × 5
#>   NAME   TYPE LENGTH FORMAT LABEL        
#>   <chr> <dbl>  <dbl> <chr>  <chr>        
#> 1 age       1      8 ""     "Age (years)"
#> 2 subj      2      3 ""     ""           
#> 3 visit     1      8 "DATE" ""
```

## What fails loud

These stop with a `sasonr_unsupported` condition:

  - `DATA=_ALL_`;
  - data set options on `DATA=`;
  - the options CENTILES and `MEMTYPE=` other than DATA, and the other
    options of the PROC statement that are not arguments of
    `sas_contents_options()`;
  - a variable table wider than LINESIZE;
  - a data frame with sort information (the `sasonr.sortedby`
    attribute), which sasonr does not check yet.

<!-- end list -->

``` r
sorted <- adsl
attr(sorted, "sasonr.sortedby") <- list(vars = "subj", descending = FALSE)
tryCatch(
  sorted |> sas_proc_contents(),
  sasonr_unsupported = conditionMessage
)
#> [1] "Unsupported: the sasonr.sortedby attribute of `sorted` (sort information on a data frame is not checked yet)"
```
