# PROC PRINT: log, listing and HTML output

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC PRINT lists the observations of a data set.

sasonr runs a PROC PRINT step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on a data frame, with `sas_proc_print()`.

A step has up to three outputs:

  - the **log**: the program lines with the NOTEs of each step;
  - the **listing**: the observations as text, laid out at `LINESIZE`;
  - the **HTML** document: the same table in the blue-and-grey style of
    the HTML destination.

The listing and the HTML document show the same text in each cell. The
listing pads the values into columns; the HTML table puts each value in
a cell of its own.

The examples use one small invented data set:

``` r
prog <- "
options nocenter;
data vitals;
  input subj $ arm $ visit sbp dbp;
  label sbp = 'Systolic BP' dbp = 'Diastolic BP';
  datalines;
S01 A 1 128 82
S01 A 2 124 80
S02 A 1 135 88
S02 A 2 131 85
S03 B 1 118 76
S03 B 2 121.5 79
;
run;
"
```

## Run a SAS program

``` r
res <- sas_run(paste(prog, "proc print data=vitals; run;"))
```

### The log

``` r
sas_log(res, echo = FALSE)
#> NOTE: The data set WORK.VITALS has 6 observations and 5 variables.
#> NOTE: There were 6 observations read from the data set WORK.VITALS.
#> NOTE: The PROCEDURE PRINT printed page 1.
```

### The listing

The `Obs` column numbers the observations. Numbers without a format
share the number of decimals of their column. Character values are on
the left, numbers on the right.

``` r
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> Obs    subj    arm    visit     sbp     dbp
#> 
#>  1     S01      A       1      128.0     82
#>  2     S01      A       2      124.0     80
#>  3     S02      A       1      135.0     88
#>  4     S02      A       2      131.0     85
#>  5     S03      B       1      118.0     76
#>  6     S03      B       2      121.5     79
```

### The HTML document

`sas_ods_html()` writes the procedure output of a result as an HTML
document:

  - the `Obs` column is the row heading;
  - numbers are on the right, character values on the left;
  - the table summary names the data set (`Data Set WORK.VITALS`).

<!-- end list -->

``` r
sas_ods_html(res, file = "print.html")
```

## VAR, ID and NOOBS

  - `VAR` chooses and orders the columns.
  - `ID` replaces the `Obs` column by a variable. In the HTML table that
    variable is the row heading.
  - `NOOBS` drops the `Obs` column.

<!-- end list -->

``` r
res <- sas_run(paste(
  prog,
  "proc print data=vitals; id subj; var visit sbp dbp; run;"
))
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> subj    visit     sbp     dbp
#> 
#> S01       1      128.0     82
#> S01       2      124.0     80
#> S02       1      135.0     88
#> S02       2      131.0     85
#> S03       1      118.0     76
#> S03       2      121.5     79
```

## Labels and SPLIT=

`LABEL` uses the variable labels as headings.

  - In the listing, a label wider than its column is split at blanks.
  - `SPLIT=` names the character where the heading breaks, in the
    listing and in the HTML table.

<!-- end list -->

``` r
res <- sas_run(paste(
  prog,
  "
data v2;
  set vitals;
  label sbp = 'Systolic/BP' dbp = 'Diastolic/BP';
run;
proc print data=v2 noobs split='/';
  var subj sbp dbp;
run;"
))
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#>         Systolic    Diastolic
#> subj       BP           BP
#> 
#> S01       128.0         82
#> S01       124.0         80
#> S02       135.0         88
#> S02       131.0         85
#> S03       118.0         76
#> S03       121.5         79
```

## BY groups, SUM and N

With `BY` the data must be sorted by the BY variables. Each group gets
its BY line and a table of its own.

`SUM` adds the total of each group and the grand total. In the HTML
table these rows are in the heading style.

``` r
res <- sas_run(paste(
  prog,
  "
proc sort data=vitals; by arm; run;
proc print data=vitals noobs;
  by arm;
  var subj visit sbp;
  sum sbp;
run;"
))
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> arm=A
#> 
#> subj    visit    sbp
#> 
#> S01       1      128
#> S01       2      124
#> S02       1      135
#> S02       2      131
#> ----             ---
#> arm              518
#> 
#> 
#> arm=B
#> 
#> subj    visit     sbp
#> 
#> S03       1      118.0
#> S03       2      121.5
#> ----             -----
#> arm              239.5
#>                  =====
#>                  757.5
```

`N` writes the number of observations of each group under its table.

``` r
res <- sas_run(paste(
  prog,
  "
proc sort data=vitals; by arm; run;
proc print data=vitals noobs n;
  by arm;
  var subj sbp;
run;"
))
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> arm=A
#> 
#> subj    sbp
#> 
#> S01     128
#> S01     124
#> S02     135
#> S02     131
#> 
#> N = 4
#> 
#> 
#> arm=B
#> 
#> subj     sbp
#> 
#> S03     118.0
#> S03     121.5
#> 
#> N = 2
```

Without `SUM`, each BY group lines up the decimals of its own values.

## Tables wider than the line

The gap between listing columns is 4 blanks, or 3, 2 or 1 when that
makes the table fit on the line. When it does not fit with a gap of 1:

  - variable names wider than one-position values are written down the
    columns;
  - otherwise the columns are split into panels, each panel repeating
    the `ID` column.

The HTML table is never split: it keeps all columns in one table.

Twelve character variables at `LS=64`:

``` r
wide <- "
options nocenter ls=64;
data w;
  length v01 v02 v03 v04 v05 v06 v07 v08 v09 v10 v11 v12 $8;
  v01 = 'xxxxxx'; v02 = 'xxxxxx'; v03 = 'xxxxxx'; v04 = 'xxxxxx';
  v05 = 'xxxxxx'; v06 = 'xxxxxx'; v07 = 'xxxxxx'; v08 = 'xxxxxx';
  v09 = 'xxxxxx'; v10 = 'xxxxxx'; v11 = 'xxxxxx'; v12 = 'xxxxxx';
run;
proc print data=w noobs;
run;
"
cat(sas_ods_listing(sas_run(wide)), sep = "\n")
#> The sasonr System
#> 
#>  v01       v02       v03       v04       v05       v06
#> 
#> xxxxxx    xxxxxx    xxxxxx    xxxxxx    xxxxxx    xxxxxx
#> 
#>  v07       v08       v09       v10       v11       v12
#> 
#> xxxxxx    xxxxxx    xxxxxx    xxxxxx    xxxxxx    xxxxxx
```

## Run the step in a session

The translation of a program writes each PROC PRINT step as one call of
`sas_proc_step()`, and `sas_run()` runs that same call. Inside it is the
call of the procedure, `sas_proc_print()`. It is written as for a data
frame, except that `data` names a data set of the session.

The parts of the step map to arguments of `sas_proc_print()`:

| SAS                                 | R argument | Example                                                  |
| ----------------------------------- | ---------- | -------------------------------------------------------- |
| `DATA=`                             | `data`     | `data = "vitals"`                                        |
| `DATA=` with data set options       | `data`     | `data = sas_dataset("vitals", keep = c(subj, sbp))`      |
| other options of the PROC statement | `options`  | `options = sas_print_options(noobs = TRUE, split = "*")` |
| VAR statement                       | `var`      | `var = c(subj, sbp)`                                     |
| ID statement                        | `id`       | `id = subj`                                              |
| BY statement                        | `by`       | `by = arm`                                               |
| SUM statement                       | `sum`      | `sum = sbp`                                              |
| FORMAT statement                    | `format`   | `format = c(sbp = "5.1")`                                |
| WHERE statement                     | `where`    | `where = sas_expr("sbp > 125")`                          |

  - `options` also takes a plain list, such as `list(noobs = TRUE)`.
  - Each statement is an argument named after it. Variable names are
    written bare, as in `var = c(subj, sbp)`.
  - `sas_expr()` takes the WHERE condition written as in the program.

For the step

    proc print data=vitals noobs label; var subj sbp; where sbp > 125; run;

the translation writes the call below. Here it runs in a session of your
own:

``` r
s <- sas_session()
invisible(sas_run(prog, session = s))

s |>
  sas_proc_step(
    sas_proc_print(
      data = "vitals",
      options = sas_print_options(noobs = TRUE, label = TRUE),
      var = c(subj, sbp),
      where = sas_expr("sbp > 125")
    )
  )

cat(sas_ods_listing(s), sep = "\n")
#> The sasonr System
#> 
#>         Systolic
#> subj       BP
#> 
#> S01        128
#> S02        135
#> S02        131
```

The step:

  - reads the data set from the session, with the NOTE in the log;
  - gives it to the procedure with the labels, formats and lengths of
    the session;
  - uses the session’s settings (LINESIZE, user formats, titles);
  - writes the listing and the log of the session.

## Run the procedure on a data frame

Called on its own, `sas_proc_print()` runs the step on a data frame,
without a session. It returns the result of the step as a value. The
`Obs` column numbers the rows of the data frame.

``` r
vitals <- res$work$vitals

p <- vitals |>
  sas_proc_print(
    options = sas_print_options(label = TRUE),
    var = c(subj, visit, sbp),
    where = sas_expr("arm = 'B'")
  )
p
```

[Procedures](https://kaipingyang.github.io/sasonr/articles/procedures.md)
explains how a result prints and how to take its parts. PROC PRINT has
no output tables: `res@ods`, `as_tibble()` and `tidy()` of its result
stop with an error. The listing and the HTML document show the printed
table.

The HTML document of the result:

## The RTF document

Under `ODS RTF FILE="path";` the table goes into an RTF document,
written at `ODS RTF CLOSE;`. The document follows the default RTF style:

  - a heading row repeated on every page;
  - BY lines;
  - tables wider than the page split into column groups.

<!-- end list -->

``` r
sas_run(paste(
  prog,
  "
ods rtf file=\"vitals.rtf\";
proc print data=vitals noobs label; var subj visit sbp dbp; run;
ods rtf close;"
))
```

## What fails loud

sasonr stops with a `sasonr_unsupported` condition, naming the SAS line,
for what it does not implement yet, for example:

  - the options WIDTH=, DOUBLE, HEADING= and ROWS=, and `N` together
    with `SUM`;
  - column panels with more than one observation, BY groups or `SUM`;
  - the page headers of a listing longer than one page under a small
    `PAGESIZE=`;
  - in the HTML table: a numeric ID variable, and a variable name that
    the listing writes on several lines.

The wide data set from above, with two observations:

``` r
sas_run(
  "
options nocenter ls=64;
data w;
  length v01 v02 v03 v04 v05 v06 v07 v08 v09 v10 v11 v12 $8;
  v01 = 'xxxxxx'; v02 = 'xxxxxx'; v03 = 'xxxxxx'; v04 = 'xxxxxx';
  v05 = 'xxxxxx'; v06 = 'xxxxxx'; v07 = 'xxxxxx'; v08 = 'xxxxxx';
  v09 = 'xxxxxx'; v10 = 'xxxxxx'; v11 = 'xxxxxx'; v12 = 'xxxxxx';
  output;
  output;
run;
proc print data=w noobs;
run;
"
)
#> Error:
#> ! Unsupported: a PROC PRINT table wider than LINESIZE with more than one observation, BY groups, SUM or N (column panels are implemented for one observation)
```
