# PROC SQL

The procedure form of PROC SQL: SQL statements run on data frames,
without a session. The result is a value (a `sasonr_proc_result`, as for
the other procedures) that holds the tables the statements created, the
reports of the SELECT statements, the macro variables they set and the
log messages.

## Usage

``` r
sas_proc_sql(sql, tables = list(), options = NULL, .settings = sas_settings())
```

## Arguments

  - sql:
    
    The SQL statements, one string.

  - tables:
    
    The input tables: a named list of data frames.

  - options:
    
    The options of the PROC SQL statement: `sas_sql_options()`, or a
    list of them.

  - .settings:
    
    The settings the statements read (LINESIZE, CENTER, the user
    formats, the TITLE lines that head the report, ...):
    `sas_settings()`.

## Value

A `sasonr_proc_result`, the result of the other procedures:

|                     |                                                                                                                                                  |
| ------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------ |
| part                | content                                                                                                                                          |
| `res@out`           | a table the statements created or changed (CREATE TABLE, CREATE VIEW, INSERT, ...), as a tibble with column attributes; `res$out` holds them all |
| `sas_ods_listing()` | the reports of the SELECT statements (`res$listing`)                                                                                             |
| `sas_log()`         | the NOTEs and WARNINGs of the statements (`res$messages`)                                                                                        |
| `res$macros`        | the macro variables set (`INTO :`, SQLOBS, SQLRC, ...): a named character vector                                                                 |
| `res$plan`          | reserved; `NULL`                                                                                                                                 |
| `res$call`          | the call                                                                                                                                         |

A view is returned as the table it gives when the statements end; a view
that cannot be read then (a table it reads was dropped) stops with an
"unsupported" error. The SELECT reports are listing lines in
`res$listing` (`sas_ods_listing()`), not ODS tables: `sas_ods_output()`,
`as_tibble()` and `tidy()` apply to ODS tables only, so for a PROC SQL
result they stop with an error that points to `sas_ods_listing()` and
`res@out`.

## Details

`sql` holds the statements of the step, each ending with a semicolon, as
between `PROC SQL;` and `QUIT;` in a SAS program. `tables` gives the
input tables by name: `tables = list(adsl = adsl)` is the table `adsl`
(or `work.adsl`) of the SQL text. The columns take their label, format
and length from the column attributes, as for `sas_proc_means()`.

The options of the PROC SQL statement are one argument, `options`
(`sas_sql_options()` or a plain list).

An ERROR of a statement stops the call with an R error (class
`sasonr_error`), as for the other procedures. The SQL text is not given
to the macro processor: a macro reference (`&name`, `%name`) outside
single-quoted strings stops with an "unsupported" error.

In a session the same call runs as a step inside `sas_proc_step()`:
there the statements read and write the WORK library of the session,
`INTO :` sets macro variables of the session and the log and the reports
go to the session. Inside `sas_proc_step()` the call takes no `tables`
and no `.settings`. This is the call `sas_script()` writes for a PROC
SQL step.

## Examples

``` r
adsl <- data.frame(
  USUBJID = c("01", "02", "03", "04"),
  ARM = c("A", "B", "A", "B"),
  AGE = c(34, 51, 47, 29)
)
res <- sas_proc_sql(
  "create table old as select usubjid, age from adsl where age > 40;
   select arm, count(*) as n into :arms separated by ' ', :n1 - :n2
     from adsl group by arm;",
  tables = list(adsl = adsl)
)
res@out$old
#> # A tibble: 2 × 2
#>   USUBJID   AGE
#>   <chr>   <dbl>
#> 1 02         51
#> 2 03         47
res$macros
#>   arms     n1     n2 sqlobs  sqlrc 
#>  "A B"    "2"    "2"    "2"    "0" 
# the report of a SELECT statement
res <- sas_proc_sql("select arm, mean(age) as mage from adsl group by arm;", tables = list(adsl = adsl))
sas_ods_listing(res)
#> [1] "The sasonr System" ""                  "ARM      mage"    
#> [4] "-------------"     "A        40.5"     "B          40"    
# the step in a session
s <- sas_session(work = list(adsl = adsl))
s |> sas_proc_step(sas_proc_sql("create table b as select * from adsl where arm = 'B';"))
sas_work(s)$b
#> # A tibble: 2 × 3
#>   USUBJID ARM     AGE
#>   <chr>   <chr> <dbl>
#> 1 02      B        51
#> 2 04      B        29
sas_session_close(s)
```
