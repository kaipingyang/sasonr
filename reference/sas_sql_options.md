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
#> 
#> ── Log ──
#> 
#> 1 WARNING
#> WARNING: Statement terminated early due to OUTOBS=2 option.
#> NOTE: The PROCEDURE SQL printed page 1.
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> usubjid       age
#> -----------------
#> 01             34
#> 03             47
```
