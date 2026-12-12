# The parts of a procedure result

`sas_out()` gives an OUTPUT data set of a procedure result as a tibble:
the variable names as the step wrote them, character values without
their trailing blanks, and the label, format, informat and length of
each variable as column attributes. `sas_tables()` gives the ODS tables
of the result as the data sets that the ODS OUTPUT statement writes.

## Usage

``` r
sas_out(x, name = NULL)

sas_tables(x, match_all = FALSE)
```

## Arguments

  - x:
    
    The result of a procedure (`sas_proc_means()`, `sas_proc_sql()`).

  - name:
    
    The name of the data set (`NULL`: the only one; a `WORK.` prefix is
    allowed).

  - match\_all:
    
    `FALSE` (the default): one data set per table name. `TRUE`: one data
    set per table.

## Value

`sas_out()`: a tibble. `sas_tables()`: a named list of tibbles (class
`sasonr_ods_data`).

## Details

By default `sas_tables()` gives one tibble per table name, the data set
of `ODS OUTPUT <name>=<data set>`. The tables of one name (one per BY
group, for example) are merged into one data set, with the BY variables
in front.

With `match_all = TRUE` it gives one tibble per table, the data sets of
`ODS OUTPUT <name>(MATCH_ALL)=<data set>`. They are named as MATCH\_ALL
names the data sets: `Summary`, `Summary1`, `Summary2`, and so on. Each
tibble has two attributes:

  - `path`: the ODS path of its table (`"Means.ByGroup2.Summary"`);

  - `by`: the values of its BY group as a named list (`NULL` without BY
    groups).

With several tables of one name, `match_all = TRUE` supports PROC MEANS
with one BY variable, one analysis variable and the statistic MEAN
alone. \#' The data sets are available for the PROC MEANS `Summary`
table and the PROC TABULATE `Table` table. Other tables, and layouts of
these tables that ODS OUTPUT does not support in sasonr, stop with an
"unsupported" error. The listing (`sas_listing()`) and the HTML view
(`sas_html()`) still show them, and `x$tables` holds them as the listing
shows them: a list with one ODS table per output object, a tibble whose
`name`, `path` and `by` attributes give its table name, ODS path and BY
group.

## Examples

``` r
df <- data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))
res <- df |> sas_proc_means(class = arm, var = aval, output = sas_stats_output(out = "m", mean = m))
sas_out(res, "m")
#> # A tibble: 3 × 4
#>   arm   `_TYPE_` `_FREQ_`     m
#>   <chr>    <dbl>    <dbl> <dbl>
#> 1 ""           0        3  2.33
#> 2 "A"          1        2  1.5 
#> 3 "B"          1        1  4   
sas_tables(res)
#> $Summary
#> # A tibble: 2 × 7
#>   arm    NObs aval_N aval_Mean aval_StdDev aval_Min aval_Max
#>   <chr> <dbl>  <dbl>     <dbl>       <dbl>    <dbl>    <dbl>
#> 1 A         2      2       1.5       0.707        1        2
#> 2 B         1      1       4        NA            4        4
#> 

# one data set per BY group
by_arm <- df |> sas_proc_means(by = arm, var = aval, stats = c(mean))
names(sas_tables(by_arm, match_all = TRUE))
#> [1] "Summary"  "Summary1"
```
