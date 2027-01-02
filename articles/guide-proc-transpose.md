# PROC TRANSPOSE

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC TRANSPOSE turns variables into observations and observations into
variables. It prints nothing: its product is the OUT= data set.

  - `VAR` chooses the variables to transpose.
  - `ID` names the new variables after the values of a variable.
  - `BY` transposes each group on its own and keeps one row per group
    and transposed variable.
  - `_NAME_` holds the name of the transposed variable, and `_LABEL_`
    its label.

sasonr runs a PROC TRANSPOSE step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on a data frame, with `sas_proc_transpose()`.

## Run a SAS program

The program below makes one row per subject and visit, with one variable
per laboratory parameter:

``` r
data_step <- "
data labs;
  input subj $ visit param $ aval;
  label aval = 'Analysis value';
  datalines;
S01 1 ALT 25
S01 1 AST 22
S01 2 ALT 28
S02 1 ALT 31
S02 1 AST 30
S02 2 ALT .
;
run;
"
res <- sas_run(paste0(
  data_step,
  "
proc transpose data=labs out=wide;
  by subj visit;
  id param;
  var aval;
run;
"
))
res$work$wide
#> # A tibble: 4 × 6
#>   subj  visit `_NAME_` `_LABEL_`        ALT   AST
#>   <chr> <dbl> <chr>    <chr>          <dbl> <dbl>
#> 1 S01       1 aval     Analysis value    25    22
#> 2 S01       2 aval     Analysis value    28    NA
#> 3 S02       1 aval     Analysis value    31    30
#> 4 S02       2 aval     Analysis value    NA    NA
```

The log shows the NOTEs of the step:

``` r
sas_log(res, echo = FALSE)
#> NOTE: The data set WORK.LABS has 6 observations and 4 variables.
#> NOTE: There were 6 observations read from the data set WORK.LABS.
#> NOTE: The data set WORK.WIDE has 4 observations and 6 variables.
```

## Run the step in a session

The translation of a program writes each PROC TRANSPOSE step as one call
of `sas_proc_step()`, and `sas_run()` runs that same call. Inside it is
the call of the procedure, `sas_proc_transpose()`. It is written as for
a data frame, except that `data` names a data set of the session.

The parts of the step map to arguments of `sas_proc_transpose()`:

| SAS                                 | R argument | Example                                                      |
| ----------------------------------- | ---------- | ------------------------------------------------------------ |
| `DATA=`                             | `data`     | `data = "labs"`                                              |
| `OUT=`                              | `out`      | `out = "wide"`                                               |
| other options of the PROC statement | `options`  | `options = sas_transpose_options(prefix = "v_", let = TRUE)` |
| VAR statement                       | `var`      | `var = aval`                                                 |
| ID statement                        | `id`       | `id = param`                                                 |
| IDLABEL statement                   | `idlabel`  | `idlabel = pname`                                            |
| COPY statement                      | `copy`     | `copy = trt`                                                 |
| BY statement                        | `by`       | `by = c(subj, visit)`                                        |
| WHERE statement                     | `where`    | `where = sas_expr("visit = 1")`                              |
| FORMAT statement                    | `format`   | `format = c(aval = "5.1")`                                   |
| LABEL statement                     | `label`    | `label = c(aval = "Value")`                                  |

The options of the PROC statement are PREFIX=, SUFFIX=, DELIMITER=,
NAME=, LABEL=, LET and NOPRINT. `options` also takes a plain list, such
as `list(prefix = "v_")`.

LABEL= is an option and LABEL is a statement:

  - the LABEL= option names the variable that holds the labels: `options
    = sas_transpose_options(label = "lab")`;
  - the LABEL statement gives variables their labels: `label = c(aval =
    "Value")`.

For the step of the program, the translation writes this call. Here it
runs in a session of your own, after the DATA step of the program:

``` r
s <- sas_session()
invisible(sas_run(data_step, session = s))

s |>
  sas_proc_step(
    sas_proc_transpose(
      data = "labs",
      out = "wide",
      by = c(subj, visit),
      id = param,
      var = aval
    )
  )

sas_work(s)$wide
#> # A tibble: 4 × 6
#>   subj  visit `_NAME_` `_LABEL_`        ALT   AST
#>   <chr> <dbl> <chr>    <chr>          <dbl> <dbl>
#> 1 S01       1 aval     Analysis value    25    22
#> 2 S01       2 aval     Analysis value    28    NA
#> 3 S02       1 aval     Analysis value    31    30
#> 4 S02       2 aval     Analysis value    NA    NA
```

The step:

  - reads the data set from the session;
  - gives it to the procedure with the labels, formats and lengths of
    the session;
  - uses the session’s settings (user formats of the ID values);
  - writes the log and the OUT= data set of the session.

Without ID, the new variables are numbered. PREFIX= replaces the `COL`
of their names:

``` r
s |>
  sas_proc_step(
    sas_proc_transpose(
      data = "labs",
      out = "wide",
      options = sas_transpose_options(prefix = "v_"),
      by = c(subj, visit),
      var = aval
    )
  )

sas_work(s)$wide
#> # A tibble: 4 × 6
#>   subj  visit `_NAME_` `_LABEL_`        v_1   v_2
#>   <chr> <dbl> <chr>    <chr>          <dbl> <dbl>
#> 1 S01       1 aval     Analysis value    25    22
#> 2 S01       2 aval     Analysis value    28    NA
#> 3 S02       1 aval     Analysis value    31    30
#> 4 S02       2 aval     Analysis value    NA    NA
```

## Run the procedure on a data frame

Called on its own, `sas_proc_transpose()` runs the step on a data frame,
without a session. It returns the result of the step as a value. The
step is built and computed as the step of a program.

``` r
labs <- data.frame(
  subj = c("S01", "S01", "S02", "S02"),
  param = c("ALT", "AST", "ALT", "AST"),
  pname = c("Alanine", "Aspartate", "Alanine", "Aspartate"),
  aval = c(25, 22, 31, 30)
)

t <- labs |>
  sas_proc_transpose(
    out = "wide",
    by = subj,
    id = param,
    idlabel = pname,
    var = aval
  )
t@out[[1]]
#> # A tibble: 2 × 4
#>   subj  `_NAME_`   ALT   AST
#>   <chr> <chr>    <dbl> <dbl>
#> 1 S01   aval        25    22
#> 2 S02   aval        31    30
```

`IDLABEL` gives the new variables their labels:

``` r
attr(t@out[[1]]$ALT, "label")
#> [1] "Alanine"
```

### The parts of the result

  - `res@out`: the OUT= data set, with the label, format and length of
    each variable as column attributes;
  - `sas_log()`: the messages;
  - `t$call`: the call.

PROC TRANSPOSE writes no ODS table and no listing. `as_tibble()` and
`res@ods` therefore have no table to give; `res@out` is the way to the
data.

A duplicate ID value in a BY group is an ERROR. With LET it is a
WARNING, and the last of the duplicates wins:

``` r
dup <- data.frame(param = c("ALT", "ALT"), aval = c(25, 28))

d <- dup |>
  sas_proc_transpose(
    out = "wide",
    options = sas_transpose_options(let = TRUE),
    id = param,
    var = aval
  )
d@out[[1]]
#> # A tibble: 1 × 2
#>   `_NAME_`   ALT
#>   <chr>    <dbl>
#> 1 aval        28
sas_log(d)
#> WARNING: The ID value "ALT" occurs twice in the input data set.
```

## What fails loud

These stop with a `sasonr_unsupported` condition:

  - a step without OUT= (the DATAn name of the output data set);
  - options of the PROC statement other than those above;
  - a missing value of an ID variable;
  - a negative or non-integer numeric ID value without a format;
  - numeric VAR variables with different formats;
  - two new variables with the same name.

<!-- end list -->

``` r
tryCatch(
  labs |> sas_proc_transpose(var = aval),
  sasonr_unsupported = conditionMessage
)
#> [1] "Unsupported: PROC TRANSPOSE without OUT= (DATAn naming) (SAS line 1)"
```
