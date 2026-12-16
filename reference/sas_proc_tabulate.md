# PROC TABULATE

The procedure form of PROC TABULATE: one step on a data frame, without a
session. The result is a value (a `sasonr_proc_result`) that holds the
tables (one ODS table per page of each TABLE statement, one set per BY
group), the OUT= and ODS OUTPUT data sets, the listing and the messages
of the step; nothing is printed until the result is printed.

## Usage

``` r
sas_proc_tabulate(
  data,
  ...,
  classdata = NULL,
  out = NULL,
  options = NULL,
  .settings = sas_settings()
)
```

## Arguments

  - data:
    
    A data frame (the input data set).

  - ...:
    
    The statements, as arguments named after them.

  - classdata:
    
    A data frame (the CLASSDATA= data set: the levels of the CLASS
    variable), or `NULL`.

  - out:
    
    The name of the OUT= data set (a string), or `NULL`.

  - options:
    
    The options of the PROC statement: `sas_tabulate_options()`, or a
    list of them.

  - .settings:
    
    The settings the procedure reads (LINESIZE, the user formats, the
    TITLE lines that head the listing, the ODS OUTPUT requests, ...):
    `sas_settings()`.

## Value

A `sasonr_proc_result`, with the parts and the printing of the result of
`sas_proc_means()`: `as_tibble()` and `tidy()` give the Table table as
its ODS OUTPUT data set (the same data set as OUT=), `sas_ods_output()`
the ODS OUTPUT data sets, `res@out` the OUT= data set,
`sas_ods_listing()` the listing and `sas_log()` the messages; `res$call`
the call. With BY groups the data set is not available.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `data` names a data set of the session (`data = "trial"`, or with
data set options `data = sas_dataset("trial", where = sas_expr("age
> 30"))`), `classdata` names a data set of the session too, and the step
writes the log, the listing and the output data sets of the session.
Inside `sas_proc_step()` the call is not run as written: the step gives
it the data sets of the session and the settings of the session.

The options of the PROC statement are one argument, `options`
(`sas_tabulate_options()` or a plain list); `data`, `classdata` and
`out` are arguments of their own. Each statement is an argument named
after it, in the order of the step (a statement given twice is two
arguments): CLASS and VAR as variable names (`class = c(arm, sex)`, `var
= age`) or the statement's text (`class = "arm / order=freq"`), `table`
built by `sas_tabulate_table()` (`table = sas_tabulate_table("sex all,
arm*n")`), KEYLABEL as its text (`keylabel = "all = 'Total'"`), `by` as
variable names, `where` built by `sas_expr()`, FORMAT and LABEL as named
vectors (`format = c(age = "5.1")`, `label = c(age = "Age (y)")`). A
value held in a variable is injected with `!!`.

The variables of the data frames take their label, format, informat and
length from the column attributes, as for `sas_proc_means()`.

## Examples

``` r
trial <- data.frame(
  arm = c("A", "A", "A", "B", "B", "B"),
  sex = c("F", "M", "F", "M", "F", "M"),
  age = c(34, 41, 29, 52, 47, 38)
)
res <- trial |>
  sas_proc_tabulate(
    class = c(arm, sex),
    var = age,
    table = sas_tabulate_table("sex all, arm*age*(n mean)")
  )
res
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> -------------------------------------------------------------------------------------
#> |                               |                        arm                        |
#> |                               |---------------------------------------------------|
#> |                               |            A            |            B            |
#> |                               |-------------------------+-------------------------|
#> |                               |           age           |           age           |
#> |                               |-------------------------+-------------------------|
#> |                               |     N      |    Mean    |     N      |    Mean    |
#> |-------------------------------+------------+------------+------------+------------|
#> |sex                            |            |            |            |            |
#> |-------------------------------|            |            |            |            |
#> |F                              |        2.00|       31.50|        1.00|       47.00|
#> |-------------------------------+------------+------------+------------+------------|
#> |M                              |        1.00|       41.00|        2.00|       45.00|
#> |-------------------------------+------------+------------+------------+------------|
#> |All                            |        3.00|       34.67|        3.00|       45.67|
#> -------------------------------------------------------------------------------------
# the cells as an OUT= data set
res <- trial |> sas_proc_tabulate(class = arm, table = sas_tabulate_table("arm, n"), out = "counts")
res@out$counts
#> # A tibble: 2 × 5
#>   arm   `_TYPE_` `_PAGE_` `_TABLE_`     N
#>   <chr> <chr>       <dbl>     <dbl> <dbl>
#> 1 A     1               1         1     3
#> 2 B     1               1         1     3
```
