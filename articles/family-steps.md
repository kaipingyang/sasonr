# The steps of a script

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

A script from `sas_translate()` is a chain of step verbs on a session.
Each verb runs one SAS step or one global statement. It changes WORK,
the log and the output of the session, and returns the session, so the
calls chain with `|>`.

## SAS statements and their R calls

| SAS                                              | R                                                                                                                 |
| ------------------------------------------------ | ----------------------------------------------------------------------------------------------------------------- |
| `DATA out; SET in; … RUN;`                       | `sas_data_step(s, data = "out", set = "in", \(df) …)`                                                             |
| `MERGE a b; BY id;`                              | `sas_data_step(s, data = …, merge = list("a", "b"), by = id, …)`                                                  |
| `OUTPUT out;`                                    | `sas_data_output(df, "out")` inside the step function                                                             |
| `SET in(WHERE=(…) KEEP=…);`                      | `sas_dataset("in", where = sas_expr("…"), keep = c(…))`                                                           |
| `PROC SORT DATA=a OUT=b; BY DESCENDING x;`       | `sas_proc_step(s, sas_proc_sort(data = "a", out = "b", by = desc(x)))`                                            |
| `PROC MEANS …;` and the other procedures         | `sas_proc_step(s, sas_proc_<name>(…))`                                                                            |
| `PROC DATASETS`, `PROC APPEND`, `PROC DELETE`    | `sas_proc_datasets()`, `sas_proc_append()`, `sas_proc_delete()`                                                   |
| `OPTIONS NOCENTER LS=100;`                       | `sas_options(s, center = FALSE, linesize = 100)`                                                                  |
| `TITLE2 "T";`                                    | `sas_title(s, "T", n = 2)`                                                                                        |
| `FOOTNOTE J=L "A" J=R "B";`                      | `sas_footnote(s, c(left = "A", right = "B"))`                                                                     |
| `LIBNAME SDTM "path" ACCESS=READONLY;`           | `sas_libname(s, "sdtm", "path", access = "readonly")`                                                             |
| `ODS HTML …;`                                    | `sas_ods_open(s, "html", …)`, see [ODS destinations](https://kaipingyang.github.io/sasonr/articles/family-ods.md) |
| a step kept as SAS text (for example macro code) | `sas_deferred(s, .sas_src = …)`                                                                                   |
| a step that stops with an ERROR                  | `sas_step_error(s, outputs = …, .sas_src = …)`                                                                    |

`.sas_src = sas_src(line, text)` attaches the SAS text of a step. The
log uses it for the source lines and the NOTEs.

## A DATA step with two output data sets

The step function gets the rows of `set` as a data frame.
`sas_data_output()` marks the rows for one output data set, like the
OUTPUT statement.

``` r
s <- sas_session(
  work = list(lb = data.frame(id = c(1, 2, 3), aval = c(5, 12, 8)))
)
s |>
  sas_data_step(
    data = c("high", "all"),
    set = "lb",
    \(df) {
      df |>
        dplyr::mutate(flag = sas_if_else(sas_gt(aval, 7) ~ 1, .else = 0)) |>
        sas_data_output("high", .when = flag == 1) |>
        sas_data_output("all", drop = "flag")
    }
  )
# the rows with AVAL above 7
sas_work(s)$high$id
#> [1] 2 3
# 2 3
```

## Procedure steps

A procedure step is `sas_proc_step()` with the call of the procedure.
The data sets are named by their WORK names.

``` r
s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
# PROC SORT DATA=a OUT=b; BY DESCENDING x;
s |> sas_proc_step(sas_proc_sort(data = "a", out = "b", by = desc(x)))
# PROC MEANS DATA=b NOPRINT; VAR x; OUTPUT OUT=m MEAN=xm;
s |>
  sas_proc_step(sas_proc_means(
    data = "b",
    options = sas_means_options(noprint = TRUE),
    var = x,
    output = sas_means_output(out = "m", mean = xm)
  ))
sas_work(s)$b$x
#> [1] 3 2 1
# 3 2 1
sas_work(s)$m$xm
#> [1] 2
# 2
```

## An ERROR stops the program

After a step that stops with an ERROR, the steps that follow are checked
but not run, as in batch mode.

``` r
s |>
  sas_step_error(
    outputs = "b2",
    .sas_src = sas_src(1L, "data b2; set a; y = ; run;")
  )
s |> sas_proc_step(sas_proc_sort(data = "a", out = "c", by = x))
# PROC SORT was not run: C has no rows
nrow(sas_work(s)$c)
#> [1] 0
# 0
```

## Data set arguments

`sas_dataset()` gives a data set with data set options. `sas_expr()` and
`sas_vars()` give a SAS expression and a SAS variable list.

``` r
# trial(where=(week > 0) keep=arm aval)
sas_dataset("trial", where = sas_expr("week > 0"), keep = c(arm, aval))
#> <sas_stmt_text> trial(keep=arm aval where=(week > 0))
# the variable list x1-x3 y
sas_vars("x1-x3 y")
#> <sas_stmt_text> x1-x3 y
```
