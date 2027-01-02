# Options of the PROC SQL statement

Builds the `options` argument of `sas_proc_sql()`: one argument per
option of the PROC SQL statement that sasonr implements, with the
default of the statement. An option that is not an argument here is not
implemented. A plain list (`options = list(outobs = 10)`) is accepted
too and checked by the same rules.

## Usage

``` r
sas_sql_options(
  noprint = FALSE,
  print = FALSE,
  number = FALSE,
  nonumber = FALSE,
  outobs = NULL,
  inobs = NULL,
  exec = FALSE,
  errorstop = FALSE,
  remerge = FALSE,
  nodouble = FALSE,
  noflow = FALSE,
  nofeedback = FALSE,
  nosortmsg = FALSE,
  warnrecurs = FALSE,
  stimer = FALSE,
  nostimer = FALSE,
  threads = FALSE,
  nothreads = FALSE
)
```

## Arguments

  - noprint, print:
    
    No report for a SELECT statement, or the report. Give one of the
    two.

  - number, nonumber:
    
    A ROW column in the report, or none (the default). Give one of the
    two.

  - outobs, inobs:
    
    A whole number of rows (0 or more).

  - exec, errorstop, remerge, nodouble, noflow, nofeedback, nosortmsg,
    warnrecurs:
    
    The defaults of the statement; accepted.

  - stimer, nostimer, threads, nothreads:
    
    Accepted; they do not change the output (STIMER adds timing
    statistics to the log, which sasonr does not write for any step).

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Details

|                                                               |                          |                                                   |
| ------------------------------------------------------------- | ------------------------ | ------------------------------------------------- |
| argument                                                      | PROC SQL option          | effect                                            |
| `noprint`, `print`                                            | NOPRINT, PRINT           | no report for SELECT (or the report, the default) |
| `number`, `nonumber`                                          | NUMBER, NONUMBER         | a ROW column in the report                        |
| `outobs`                                                      | OUTOBS=                  | at most this many rows per result, with a WARNING |
| `inobs`                                                       | INOBS=                   | at most this many rows read from each table       |
| `exec`, `errorstop`, `remerge`                                | EXEC, ERRORSTOP, REMERGE | the defaults of a batch step                      |
| `nodouble`, `noflow`, `nofeedback`, `nosortmsg`, `warnrecurs` | NODOUBLE, ...            | the defaults                                      |
| `stimer`, `nostimer`, `threads`, `nothreads`                  | STIMER, ...              | accepted; no change to the output                 |

Not implemented, so they stop with an error (in a SAS program too):
NOEXEC, NOERRORSTOP, DOUBLE, FLOW, FEEDBACK, SORTMSG, NOWARNRECURS,
LOOPS=, UNDO\_POLICY= and the others. NOREMERGE and SORTSEQ=ASCII are
taken in a SAS program only.

## Examples

``` r
sas_sql_options(outobs = 2, number = TRUE)
#> <sasonr PROC SQL options>
#>   outobs = 2
#>   number = TRUE
adsl <- data.frame(usubjid = c("01", "02", "03"), age = c(34, 51, 47))
sas_proc_sql(
  "select * from adsl order by age;",
  tables = list(adsl = adsl),
  options = sas_sql_options(outobs = 2)
)
#> <sasonr::sas_sql_result>
#>  @ tables     : list()
#>  @ descriptors: list()
#>  @ ods        : List of 1
#>  .. $ : <sasonr.ods::sas_ods_table>
#>  ..  ..@ data    :  tibble [2 × 2] (S3: tbl_df/tbl/data.frame)
#>  $ .c3: chr [1:2] "01" "03"
#>  $ .c4: num [1:2] 34 47
#>  ..  ..@ template: <sasonr.ods::sas_table_template>
#>  .. .. .. @ name   : NULL
#>  .. .. .. @ kind   : chr "base.sql"
#>  .. .. .. @ cols   :  tibble [2 × 10] (S3: tbl_df/tbl/data.frame)
#>  $ name  : chr [1:2] ".c3" ".c4"
#>  $ label : chr [1:2] NA NA
#>  $ format:List of 2
#>   ..$ : NULL
#>   ..$ : NULL
#>  $ align : chr [1:2] "left" "left"
#>  $ role  : chr [1:2] "var" "var"
#>  $ hidden: logi [1:2] FALSE FALSE
#>  $ width : num [1:2] NA NA
#>  $ var   : chr [1:2] NA NA
#>  $ stat  : chr [1:2] NA NA
#>  $ info  :List of 2
#>   ..$ :List of 7
#>   .. ..$ type    : chr "char"
#>   .. ..$ char    : logi TRUE
#>   .. ..$ len     : int 2
#>   .. ..$ disp    : chr "usubjid"
#>   .. ..$ label   : NULL
#>   .. ..$ fmt     : NULL
#>   .. ..$ informat: NULL
#>   ..$ :List of 7
#>   .. ..$ type    : chr "num"
#>   .. ..$ char    : logi FALSE
#>   .. ..$ len     : int 8
#>   .. ..$ disp    : chr "age"
#>   .. ..$ label   : NULL
#>   .. ..$ fmt     : NULL
#>   .. ..$ informat: NULL
#>  .. .. .. @ header :  tibble [2 × 5] (S3: tbl_df/tbl/data.frame)
#>  $ level  : int [1:2] 1 1
#>  $ text   :List of 2
#>   ..$ : chr "usubjid"
#>   ..$ : chr "age"
#>  $ span   : int [1:2] 1 1
#>  $ columns:List of 2
#>   ..$ : chr ".c3"
#>   ..$ : chr ".c4"
#>  $ role   : chr [1:2] "var" "var"
#>  .. .. .. @ display: NULL
#>  .. .. .. @ rows   : NULL
#>  .. .. .. @ notes  : chr(0) 
#>  .. .. .. @ options: List of 1
#>  .. .. .. .. $ sql:List of 3
#>  .. .. .. ..  ..$ number  : logi FALSE
#>  .. .. .. ..  ..$ linesize: int 132
#>  .. .. .. ..  ..$ line    : int 2
#>  ..  ..@ name    : chr "SQL_Results"
#>  ..  ..@ label   : chr "Query Results"
#>  ..  ..@ path    : chr "SQL.SQL_Results"
#>  ..  ..@ by      : NULL
#>  ..  ..@ context : <sasonr.ods::sas_ods_context>
#>  .. .. .. @ proc         : chr "SQL"
#>  .. .. .. @ proc_title   : NULL
#>  .. .. .. @ proclabel    : NULL
#>  .. .. .. @ step         : int 0
#>  .. .. .. @ titles       : chr(0) 
#>  .. .. .. @ footnotes    : chr(0) 
#>  .. .. .. @ title_runs   : NULL
#>  .. .. .. @ footnote_runs: NULL
#>  .. .. .. @ center       : NULL
#>  .. .. .. @ nocenter     : NULL
#>  .. .. .. @ styled       : logi FALSE
#>  .. .. .. @ escapechar   : NULL
#>  .. .. .. @ line         : NULL
#>  .. .. .. @ listing      : NULL
#>  .. .. .. @ title_segs   : list()
#>  .. .. .. @ footnote_segs: list()
#>  @ events     :  tibble [1 × 6] (S3: tbl_df/tbl/data.frame)
#>  $ stmt : int 1
#>  $ line : int 2
#>  $ level: chr "warning"
#>  $ id   : chr "sql.outobs"
#>  $ args :List of 1
#>   ..$ :List of 1
#>   .. ..$ n: int 2
#>  $ text : chr "WARNING: Statement terminated early due to OUTOBS=2 option."
#>  @ into       : Named chr [1:2] "2" "0"
#>  .. - attr(*, "names")= chr [1:2] "sqlobs" "sqlrc"
#>  @ counts     : num 2
#>  @ status     : chr "ok"
#>  @ removed    : chr(0) 
#>  @ views      : list()
#>  @ last       : NULL
#>  @ state      : List of 2
#>  .. $ options   :List of 1
#>  ..  ..$ outobs: num 2
#>  .. $ mono_carry: logi FALSE
#>  @ work_out   : list()
```
