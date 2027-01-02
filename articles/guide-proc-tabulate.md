# PROC TABULATE

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC TABULATE builds a table from CLASS and VAR variables and a TABLE
statement:

  - the TABLE statement gives the page, row and column dimensions;
  - `*` crosses elements, blanks concatenate them;
  - `ALL` adds totals.

sasonr writes the table in the listing with its box lines, as an ODS
table, and in the HTML or RTF document.

sasonr runs a PROC TABULATE step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on a data frame, with `sas_proc_tabulate()`.

## Run a SAS program

All examples in this section use the same DATA step:

``` r
prog <- "
data trial;
  input arm $ sex $ age;
  datalines;
A F 34
A M 41
A F 29
B M 52
B F 47
B M 38
;
run;
"
```

### Counts by two classes

``` r
res <- sas_run(paste(
  prog,
  "
proc tabulate data=trial;
  class arm sex;
  table sex all, arm*n;
run;"
))
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> -----------------------------------------------------------
#> |                               |           arm           |
#> |                               |-------------------------|
#> |                               |     A      |     B      |
#> |                               |------------+------------|
#> |                               |     N      |     N      |
#> |-------------------------------+------------+------------|
#> |sex                            |            |            |
#> |-------------------------------|            |            |
#> |F                              |        2.00|        1.00|
#> |-------------------------------+------------+------------|
#> |M                              |        1.00|        2.00|
#> |-------------------------------+------------+------------|
#> |All                            |        3.00|        3.00|
#> -----------------------------------------------------------
```

### Statistics of an analysis variable

``` r
res <- sas_run(paste(
  prog,
  "
proc tabulate data=trial;
  class arm;
  var age;
  table arm all, age*(n mean min max);
run;"
))
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> -------------------------------------------------------------------------------------
#> |                               |                        age                        |
#> |                               |---------------------------------------------------|
#> |                               |     N      |    Mean    |    Min     |    Max     |
#> |-------------------------------+------------+------------+------------+------------|
#> |arm                            |            |            |            |            |
#> |-------------------------------|            |            |            |            |
#> |A                              |        3.00|       34.67|       29.00|       41.00|
#> |-------------------------------+------------+------------+------------+------------|
#> |B                              |        3.00|       45.67|       38.00|       52.00|
#> |-------------------------------+------------+------------+------------+------------|
#> |All                            |        6.00|       40.17|       29.00|       52.00|
#> -------------------------------------------------------------------------------------
```

### The HTML document

The same table as an HTML document, from `sas_ods_html()`:

### CLASSDATA= and OUT=

  - `CLASSDATA=` names a data set whose values are the levels of the
    CLASS variable; with `EXCLUSIVE`, only those levels.
  - It is read on its own, after `DATA=`: the WHERE statement does not
    apply to it.
  - `OUT=` writes the cells of the table as a data set.

<!-- end list -->

``` r
res <- sas_run(paste(
  prog,
  "
data arms;
  input arm $;
  datalines;
A
B
C
;
run;
proc tabulate data=trial classdata=arms;
  class arm;
  var age;
  table arm, age*(n mean);
run;
proc tabulate data=trial out=cells;
  class arm;
  var age;
  table arm, age*(n mean);
run;"
))
res$work$cells
#> # A tibble: 2 × 6
#>   arm   `_TYPE_` `_PAGE_` `_TABLE_` age_N age_Mean
#>   <chr> <chr>       <dbl>     <dbl> <dbl>    <dbl>
#> 1 A     1               1         1     3     34.7
#> 2 B     1               1         1     3     45.7
```

## Run the step in a session

The translation of a program writes each PROC TABULATE step as one call
of `sas_proc_step()`, and `sas_run()` runs that same call. Inside it is
the call of the procedure, `sas_proc_tabulate()`. It is written as for a
data frame, except that `data` and `classdata` name data sets of the
session.

The parts of the step map to arguments of `sas_proc_tabulate()`:

| SAS                                 | R argument  | Example                                                                          |
| ----------------------------------- | ----------- | -------------------------------------------------------------------------------- |
| `DATA=`                             | `data`      | `data = "trial"`                                                                 |
| `CLASSDATA=`                        | `classdata` | `classdata = "arms"`                                                             |
| `OUT=`                              | `out`       | `out = "cells"`                                                                  |
| other options of the PROC statement | `options`   | `options = sas_tabulate_options(missing = TRUE, order = "freq", format = "8.2")` |
| CLASS statement                     | `class`     | `class = c(arm, sex)`                                                            |
| VAR statement                       | `var`       | `var = age`                                                                      |
| TABLE statement                     | `table`     | `table = sas_tabulate_table("sex all, arm*n")`                                   |
| BY statement                        | `by`        | `by = arm`                                                                       |
| WHERE statement                     | `where`     | `where = sas_expr("age > 30")`                                                   |
| FORMAT statement                    | `format`    | `format = c(age = "5.1")`                                                        |
| LABEL statement                     | `label`     | named vector                                                                     |

  - `options` also takes a plain list.
  - The dimensions of the TABLE statement are SAS syntax, marked with
    `sas_tabulate_table()`. It checks its text with the TABLE parser, so
    a table the parser does not accept fails at the call, not inside the
    procedure.
  - The FORMAT= option and the FORMAT statement do not clash: one is in
    `options`, the other is the `format` argument.

Take this step, with both the FORMAT= option and a FORMAT statement:

``` r
res_call <- sas_run(paste(
  prog,
  "
proc tabulate data=trial format=6.1;
  class arm sex;
  var age;
  format age 5.1;
  table sex all, arm*age*(n mean);
run;"
))
```

The translation writes this call. Here it runs in a session of your own:

``` r
s <- sas_session(work = list(trial = res_call$work$trial))

s |>
  sas_proc_step(
    sas_proc_tabulate(
      data = "trial",
      options = sas_tabulate_options(format = "6.1"),
      class = c(arm, sex),
      var = age,
      format = c(age = "5.1"),
      table = sas_tabulate_table("sex all, arm*age*(n mean)")
    )
  )

cat(sas_ods_listing(s), sep = "\n")
#> The sasonr System
#> 
#> -------------------------------------------------------------
#> |                               |            arm            |
#> |                               |---------------------------|
#> |                               |      A      |      B      |
#> |                               |-------------+-------------|
#> |                               |     age     |     age     |
#> |                               |-------------+-------------|
#> |                               |  N   | Mean |  N   | Mean |
#> |-------------------------------+------+------+------+------|
#> |sex                            |      |      |      |      |
#> |-------------------------------|      |      |      |      |
#> |F                              |   2.0|  31.5|   1.0|  47.0|
#> |-------------------------------+------+------+------+------|
#> |M                              |   1.0|  41.0|   2.0|  45.0|
#> |-------------------------------+------+------+------+------|
#> |All                            |   3.0|  34.7|   3.0|  45.7|
#> -------------------------------------------------------------
```

The step:

  - reads the data set from the session, with the NOTE in the log;
  - gives it to the procedure with the labels, formats and lengths of
    the session;
  - uses the session’s settings (LINESIZE, user formats, titles);
  - writes the listing, the log and the OUT= data set of the session.

## Run the procedure on a data frame

Called on its own, `sas_proc_tabulate()` runs the step on a data frame,
without a session. It returns the result of the step as a value. The
step is built and computed as the step of a program, so the table is the
one the program gives.

Nothing is printed when the result is made; printing it shows the
output. In a document such as this page that is the HTML document;
`options(sasonr.print = "listing")` chooses the listing.

``` r
trial <- data.frame(
  arm = c("A", "A", "A", "B", "B", "B"),
  sex = c("F", "M", "F", "M", "F", "M"),
  age = c(34, 41, 29, 52, 47, 38)
)

tb <- trial |>
  sas_proc_tabulate(
    class = c(arm, sex),
    var = age,
    table = sas_tabulate_table("sex all, arm*age*(n mean)")
  )
tb
```

### The listing and the tables

`sas_ods_listing()` gives the listing of a result. Here the TITLE line
is given in the settings:

``` r
tb2 <- trial |>
  sas_proc_tabulate(
    class = arm,
    var = age,
    table = sas_tabulate_table("arm all, age*(n mean)"),
    .settings = sas_settings(titles = "Age by arm")
  )
cat(sas_ods_listing(tb2), sep = "\n")
#> Age by arm
#> 
#> -----------------------------------------------------------
#> |                               |           age           |
#> |                               |-------------------------|
#> |                               |     N      |    Mean    |
#> |-------------------------------+------------+------------|
#> |arm                            |            |            |
#> |-------------------------------|            |            |
#> |A                              |        3.00|       34.67|
#> |-------------------------------+------------+------------|
#> |B                              |        3.00|       45.67|
#> |-------------------------------+------------+------------|
#> |All                            |        6.00|       40.17|
#> -----------------------------------------------------------
```

[Procedures](https://kaipingyang.github.io/sasonr/articles/procedures.md)
explains how a result prints and how to take its parts. For PROC
TABULATE, `as_tibble()` and `tidy()` give the Table table as the data
set of `ODS OUTPUT Table=`, the same data set as OUT=. With BY groups
that data set is not available, and they stop with an “unsupported”
error.

``` r
tibble::as_tibble(tb2)
#> # A tibble: 3 × 6
#>   arm   `_TYPE_` `_PAGE_` `_TABLE_` age_N age_Mean
#>   <chr> <chr>       <dbl>     <dbl> <dbl>    <dbl>
#> 1 "A"   1               1         1     3     34.7
#> 2 "B"   1               1         1     3     45.7
#> 3 ""    0               1         1     6     40.2
```

### CLASSDATA and OUT

`classdata` takes a data frame of levels:

``` r
arms <- data.frame(arm = c("A", "B", "C"))

tb3 <- trial |>
  sas_proc_tabulate(
    classdata = arms,
    class = arm,
    var = age,
    table = sas_tabulate_table("arm, age*(n mean)")
  )
cat(sas_ods_listing(tb3), sep = "\n")
#> The sasonr System
#> 
#> -----------------------------------------------------------
#> |                               |           age           |
#> |                               |-------------------------|
#> |                               |     N      |    Mean    |
#> |-------------------------------+------------+------------|
#> |arm                            |            |            |
#> |-------------------------------|            |            |
#> |A                              |        3.00|       34.67|
#> |-------------------------------+------------+------------|
#> |B                              |        3.00|       45.67|
#> |-------------------------------+------------+------------|
#> |C                              |        0.00|           .|
#> -----------------------------------------------------------
```

`res@out` returns the OUT= data set:

``` r
tb4 <- trial |>
  sas_proc_tabulate(
    out = "cells",
    class = arm,
    var = age,
    table = sas_tabulate_table("arm, age*(n mean)")
  )
tb4@out$cells
#> # A tibble: 2 × 6
#>   arm   `_TYPE_` `_PAGE_` `_TABLE_` age_N age_Mean
#>   <chr> <chr>       <dbl>     <dbl> <dbl>    <dbl>
#> 1 A     1               1         1     3     34.7
#> 2 B     1               1         1     3     45.7
```
