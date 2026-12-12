# PROC SORT, DATASETS and other procedures as R calls

Run a PROC SORT, DATASETS, APPEND or DELETE step in a session from R
arguments; the log, the listing and WORK of the session change as with
`sas_run()`. These are the calls `sas_script()` writes for these steps,
and the calls `sas_run()` itself runs for them.

## Usage

``` r
sas_proc_sort(session, data = NULL, out = NULL, ..., .sas_src = NULL)

sas_proc_datasets(session, ..., .sas_src = NULL)

sas_proc_append(session, base = NULL, data = NULL, ..., .sas_src = NULL)

sas_proc_delete(session, data = NULL, ..., .sas_src = NULL)
```

## Arguments

  - session:
    
    A session from `sas_session()`.

  - data, out:
    
    The input and output data sets (`out` for PROC SORT only; without it
    PROC SORT sorts `data` in place).

  - ...:
    
    Switches and valued options of the PROC statement, and the
    statements. PROC SORT: `nodupkey`, `noduprecs`, `equals`,
    `noequals`, `force`, `tagsort`, `threads`, `nothreads`, `overwrite`;
    statements `by` (required) and `where`. PROC MEANS, SUMMARY,
    UNIVARIATE, FREQ, TABULATE, COMPARE, CONTENTS, TRANSPOSE, RANK and
    PRINT: see `sas_proc_step()`, `sas_proc_means()`,
    `sas_proc_univariate()`, `sas_proc_freq()`, `sas_proc_tabulate()`,
    `sas_proc_compare()`, `sas_proc_contents()`, `sas_proc_transpose()`,
    `sas_proc_rank()` and `sas_proc_print()`. PROC APPEND: `base`,
    `data`, `force`, `nowarn`. PROC DELETE: `data`, one data set or
    several (`data = c("a", "b")`). PROC DATASETS: `library` (WORK),
    `nolist`, `nodetails`, `details`, `kill`, `noprint`, `nowarn`,
    `force`; statements `delete`, `change`, `modify`, `format`,
    `informat`, `label`, `rename`, `attrib`, `contents`, `append`, in
    the order of the step (`modify = "a"` before the statements that
    change data set `a`). PROC FORMAT: see `sas_proc_format()` (the step
    is `sas_proc_step(s, sas_proc_format(...))`). The FORMAT statement
    takes a named vector (`format = c(aval = "8.2")`). A statement value
    held in a variable is injected with `!!`. Any other argument fails.

  - .sas\_src:
    
    The SAS source of the step, `sas_src()`: the source echo and line
    numbers of the log. Without it the log echoes a SAS form of the call
    from line 1.

  - base:
    
    The BASE= data set of PROC APPEND (a name).

## Value

The session, invisibly.

## Details

Options of the PROC statement are arguments: `data` and `out` name data
sets (`"adsl"`, `"lib.adsl"`; with data set options built by
`sas_dataset()`: `sas_dataset("adsl", where = sas_expr("age > 30"))`);
switches are `TRUE` (`nodupkey = TRUE`); valued options are strings or
numbers.

Each statement is an argument named after it, in the order of the step
(a statement given twice is two arguments): variable names (`by =
c(usubjid, desc(age))`, `var = c(a, b)`), or the statement's SAS text as
strings (`by = c("usubjid", "descending age")`, `var = "x1-x5"`, `format
= "aval 8.2"`); a WHERE condition is built by `sas_expr()` (`where =
sas_expr("age > 30")`). A vector held in a variable is injected with
`!!`.

## Examples

``` r
s <- sas_session(work = list(a = data.frame(id = c(2, 1, 3), x = c(5, NA, 7))))
s |> sas_proc_sort(data = "a", out = "b", by = desc(id))
sas_work(s)$b
#> # A tibble: 3 × 2
#>      id     x
#>   <dbl> <dbl>
#> 1     3     7
#> 2     2     5
#> 3     1    NA
s |>
  sas_proc_step(sas_proc_print(
    data = "b",
    options = sas_print_options(noobs = TRUE),
    var = c(id, x),
    where = sas_expr("id > 1")
  ))
cat(sas_listing(s), sep = "\n")
#> id    x
#> 
#>  3    7
#>  2    5
```
