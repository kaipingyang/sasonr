# The output data sets and ODS tables of a procedure result

A procedure function such as `sas_proc_means()` returns a result object
(an S7 object of class `sasonr_proc_result`). It is a self-contained
value: it keeps working after the session that ran the step is gone. Two
properties give its data:

## Value

`res@out` is a named list of tibbles; `res@ods` is a `sas_ods` object.

## Details

  - `res@out` gives the OUTPUT data sets (the data sets of OUT= and of
    the OUTPUT statement) as a named list of tibbles, one per data set,
    named by the data set in lower case (`res@out$stats`).

  - `res@ods` gives a `sas_ods` value of `sasonr.ods`: its `@tables`
    property is the list of ODS tables (`sas_ods_table`) of the result,
    and its computed `@output` property gives the data sets that the ODS
    OUTPUT statement writes as a named list of tibbles named by the ODS
    table names as SAS spells them (`res@ods@output$Summary`).
    `res@ods@names` and `res@ods@paths` give the table names and paths.

Each tibble has the variable names as the step wrote them, character
values without their trailing blanks, and the label, format, informat
and length of each variable as column attributes.

`res@ods@output` has one tibble per table name, the data set of `ODS
OUTPUT <name>=<data set>`. The tables of one name (one per BY group, for
example) are stacked into one data set, with the BY variables in front.

The data sets are available for the PROC MEANS `Summary` table and the
PROC TABULATE `Table` table. Other tables, and layouts of these tables
that ODS OUTPUT does not support in sasonr, stop with an "unsupported"
error. The listing (`sas_ods_listing()`) and the HTML view
(`sas_ods_html()`) still show them, and `x$tables` holds them as the
listing shows them: a list with one ODS table per output object, a
tibble whose `name`, `path` and `by` attributes give its table name, ODS
path and BY group.

In a session, the ODS OUTPUT statement (`sas_ods_output()`) writes the
tables to WORK data sets (`sas_work()`).

## Examples

``` r
df <- data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))
res <- df |> sas_proc_means(class = arm, var = aval, output = sas_means_output(out = "m", mean = m))
res@out$m
#> # A tibble: 3 × 4
#>   arm   `_TYPE_` `_FREQ_`     m
#>   <chr>    <dbl>    <dbl> <dbl>
#> 1 ""           0        3  2.33
#> 2 "A"          1        2  1.5 
#> 3 "B"          1        1  4   
# the OUT= data set: one row per class level and the overall row
names(res@ods@output)
#> [1] "Summary"
# "Summary"

# the Summary tables of the BY groups, stacked
by_arm <- df |> sas_proc_means(by = arm, var = aval, stats = c(mean))
by_arm@ods@output$Summary
#> # A tibble: 2 × 2
#>   arm   aval_Mean
#>   <chr>     <dbl>
#> 1 A           1.5
#> 2 B           4  
# one row per BY group
```
