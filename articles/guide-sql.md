# PROC SQL

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC SQL is parsed by sasonr’s own SQL parser. Joins and grouping run on
DuckDB. The SAS semantics are applied in R:

  - missing values sort and compare as the smallest value;
  - character comparisons ignore trailing blanks;
  - summary statistics are merged back to detail rows (“remerging”),
    with the remerge NOTE;
  - `CALCULATED` columns and `INTO :macro-variable` are supported.

sasonr runs a PROC SQL step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a procedure on data frames, with `sas_proc_sql()`;
  - as a step in a session, with `sas_proc_step(s, sas_proc_sql(...))`.

## 1\. The SAS program

``` r
res <- sas_run(
  "
data a;
  input g $ v;
  datalines;
A 1
B 2
A 3
;
run;
proc sql noprint;
  select distinct g into :glist separated by ',' from a;
  create table s as
    select g, sum(v) as tot, calculated tot * 2 as dbl,
           case when calculated tot > 3 then 'H' else 'L' end as cls
    from a group by g;
quit;
%put glist=&glist;
"
)
sas_log(res)
#> 1          
#> 2          data a;
#> 3            input g $ v;
#> 4            datalines;
#> 
#> NOTE: The data set WORK.A has 3 observations and 2 variables.
#> 8          ;
#> 9          run;
#> 10         proc sql noprint;
#> 11           select distinct g into :glist separated by ',' from a;
#> 12           create table s as
#> 13             select g, sum(v) as tot, calculated tot * 2 as dbl,
#> 14                    case when calculated tot > 3 then 'H' else 'L' end as cls
#> 15             from a group by g;
#> NOTE: Table WORK.S created, with 2 rows and 4 columns.
#> 
#> 16         quit;
#> 17         %put glist=&glist;
#> glist=A,B
res$work$s
#> # A tibble: 2 × 4
#>   g       tot   dbl cls  
#>   <chr> <dbl> <dbl> <chr>
#> 1 A         4     8 H    
#> 2 B         2     4 L
```

## 2\. The same step on data frames

`sas_proc_sql()` takes the SQL statements of the step as one string, the
statements between `PROC SQL;` and `QUIT;`. It needs no session:

| argument    | what it holds                                                                           |
| ----------- | --------------------------------------------------------------------------------------- |
| `sql`       | the SQL statements, each ending with a semicolon                                        |
| `tables`    | the input tables, a named list of data frames: `list(a = a)` is table `a` (or `work.a`) |
| `options`   | the options of the PROC SQL statement, `sas_sql_options()`                              |
| `.settings` | LINESIZE, CENTER, user formats and TITLE lines, `sas_settings()`                        |

``` r
a <- data.frame(g = c("A", "B", "A"), v = c(1, 2, 3))
res <- sas_proc_sql(
  "
  select distinct g into :glist separated by ',' from a;
  create table s as
    select g, sum(v) as tot, calculated tot * 2 as dbl,
           case when calculated tot > 3 then 'H' else 'L' end as cls
    from a group by g;
  ",
  tables = list(a = a),
  options = sas_sql_options(noprint = TRUE)
)
```

## 3\. The result

The result is a `sas_sql_result` value with properties for the tables,
the SELECT reports and the `INTO :` targets:

| part                   | content                                                                  |
| ---------------------- | ------------------------------------------------------------------------ |
| `res@tables[["s"]]`    | a table the statements created or changed (a view as the table it gives) |
| `sas_ods_listing(res)` | the reports of the SELECT statements                                     |
| `res@into[["glist"]]`  | the value of an `INTO :` target                                          |
| `res@events`           | the log messages of the statements, with their level and text            |
| `res@counts`           | the row counts per statement                                             |

``` r
res
#> <sasonr::sas_sql_result>
#>  @ tables     : List of 1
#>  .. $ s: tibble [2 × 4] (S3: tbl_df/tbl/data.frame)
#>  ..  ..$ g  : chr [1:2] "A" "B"
#>  ..  ..$ tot: num [1:2] 4 2
#>  ..  ..$ dbl: num [1:2] 8 4
#>  ..  ..$ cls: chr [1:2] "H" "L"
#>  ..  ..- attr(*, "sasonr.sortedby_unknown")= logi FALSE
#>  ..  ..- attr(*, "sasonr.sort_trust")= logi TRUE
#>  ..  ..- attr(*, "sasonr.unordered")= logi FALSE
#>  @ descriptors: List of 1
#>  .. $ s: <sasonr.functions::sas_descriptor>
#>  ..  ..@ names         : chr [1:4] "g" "tot" "dbl" "cls"
#>  ..  ..@ disp          : chr [1:4] "g" "tot" "dbl" "cls"
#>  ..  ..@ types         : chr [1:4] "char" "num" "num" "char"
#>  ..  ..@ lengths       : int [1:4] 1 8 8 1
#>  ..  ..@ formats       : List of 4
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  ..  ..@ informats     : List of 4
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  ..  ..@ labels        : List of 4
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  .. .. .. $ : NULL
#>  ..  ..@ memlabel      : chr ""
#>  ..  ..@ typemem       : chr ""
#>  ..  ..@ sortedby      : List of 4
#>  .. .. .. $ vars      : chr "g"
#>  .. .. .. $ descending: logi FALSE
#>  .. .. .. $ nodupkey  : logi TRUE
#>  .. .. .. $ noduprec  : logi FALSE
#>  ..  ..@ sort_known    : logi TRUE
#>  ..  ..@ sort_validated: logi TRUE
#>  @ ods        : list()
#>  @ events     :  tibble [2 × 6] (S3: tbl_df/tbl/data.frame)
#>  $ stmt : int [1:2] 2 2
#>  $ line : int [1:2] 4 4
#>  $ level: chr [1:2] "note" "echo"
#>  $ id   : chr [1:2] "sql.table_created" "echo"
#>  $ args :List of 2
#>   ..$ :List of 3
#>   .. ..$ name: chr "S"
#>   .. ..$ nrow: int 2
#>   .. ..$ ncol: int 4
#>   ..$ : list()
#>  $ text : chr [1:2] "NOTE: Table WORK.S created, with 2 rows and 4 columns." ""
#>  @ into       : Named chr [1:3] "A,B" "2" "0"
#>  .. - attr(*, "names")= chr [1:3] "glist" "sqlobs" "sqlrc"
#>  @ counts     : num [1:2] 2 2
#>  @ status     : chr "ok"
#>  @ removed    : chr(0) 
#>  @ views      : list()
#>  @ last       : List of 2
#>  .. $ name: chr "s"
#>  .. $ view: logi FALSE
#>  @ state      : List of 2
#>  .. $ options   :List of 1
#>  ..  ..$ noprint: logi TRUE
#>  .. $ mono_carry: logi FALSE
#>  @ work_out   : list()
res@tables[["s"]]
#> # A tibble: 2 × 4
#>   g       tot   dbl cls  
#>   <chr> <dbl> <dbl> <chr>
#> 1 A         4     8 H    
#> 2 B         2     4 L
res@into[["glist"]]
#> [1] "A,B"
```

A SELECT statement without `INTO` writes a report:

``` r
res <- sas_proc_sql(
  "select g, sum(v) as tot from a group by g;",
  tables = list(a = a),
  options = sas_sql_options(number = TRUE)
)
sas_ods_listing(res)
#> [1] "   Row  g       tot" "-------------------" "     1  A         4"
#> [4] "     2  B         2"
```

An ERROR stops the call with an R error, as for the other procedures:

``` r
sas_proc_sql("select nosuch from a;", tables = list(a = a))
#> Error:
#> ! Syntax error: The following columns were not found in the contributing tables: nosuch. (SAS line 2)
```

## In a session

Inside `sas_proc_step()` the same call reads and writes the WORK library
of the session. `INTO :` sets macro variables of the session, and the
log and the report go to the session. This is the call `sas_script()`
writes for a PROC SQL step.

``` r
s <- sas_session(work = list(a = a))
s |>
  sas_proc_step(sas_proc_sql(
    "create table s as select g, sum(v) as tot from a group by g;
     select count(*) into :ng trimmed from s;",
    options = sas_sql_options(noprint = TRUE)
  ))
sas_work(s)$s
#> # A tibble: 2 × 2
#>   g       tot
#>   <chr> <dbl>
#> 1 A         4
#> 2 B         2
sas_macro_vars(s)$ng
#> [1] "2"
sas_session_close(s)
```

## HTML output

A SELECT statement that prints a report also sends it to the HTML
destination, as the other procedures do. Each query is one table, “Query
Results”:

  - the column labels (or names) head the columns;
  - numbers are on the right, character values on the left;
  - with the NUMBER option the row numbers come first, in a “Row”
    column;
  - the TITLE and FOOTNOTE lines in effect when the query runs head and
    end it;
  - a query that selects no rows writes its titles and no table.

`sas_ods_html()` gives the document, the results page shows it, and `ODS
HTML FILE=` writes it to a file. A column without a name or label
(`select x + 1 from a`) has no HTML view yet: `sas_ods_html()` stops
with an “unsupported” error.

``` r
res <- sas_run(
  "
data a;
  input g $ v;
  datalines;
A 1
B 2
A 3
;
run;
title 'Totals by group';
proc sql;
  select g label='Group', sum(v) as tot from a group by g;
quit;
"
)
doc <- sas_ods_html(res)
grepl("Procedure SQL: Query Results", doc, fixed = TRUE)
#> [1] TRUE
```

## Remerging summary statistics

``` r
res <- sas_run(
  "
data a;
  input id $ grp $ x;
  datalines;
1 A 10
2 A 30
3 B 5
;
run;
proc sql;
  create table pct as
    select id, grp, x, x / sum(x) * 100 as pct
    from a group by grp;
quit;
"
)
grep("remerging", res$log, value = TRUE)
#> [1] "NOTE: The query requires remerging summary statistics back with the original data."
res$work$pct
#> # A tibble: 3 × 4
#>   id    grp       x   pct
#>   <chr> <chr> <dbl> <dbl>
#> 1 1     A        10    25
#> 2 2     A        30    75
#> 3 3     B         5   100
```
