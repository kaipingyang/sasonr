# Run a SAS program on the R engine

The macro processor hands complete steps to the executor one at a time
(at RUN; / QUIT; / step boundaries), so CALL SYMPUT(X) results are
visible to the macro code that follows the step, including inside macro
bodies.

## Usage

``` r
sas_run(
  code,
  file = NULL,
  work = list(),
  level = c("auto", "L3"),
  on_error = getOption("sasonr.on_error", c("sas", "abort")),
  session = NULL
)
```

## Arguments

  - code:
    
    SAS source code. Give either `code` or `file`.

  - file:
    
    The path of a SAS program file (`.sas`), read as UTF-8 text, instead
    of `code`.

  - work:
    
    Named list of input data frames available as `WORK` data sets.

  - level:
    
    `"auto"` (choose L1/L2/L3 per step) or `"L3"` (force row loops).

  - on\_error:
    
    What an ERROR of the program does (a syntax error, an unknown
    function, a missing input data set, an ERROR in PROC SQL ...).
    `"sas"` (the default; option `sasonr.on_error`) uses the batch-mode
    error handling: the failing step is not run, syntax-check mode
    (OBS=0) applies to the rest of the program (later steps are compiled
    but not run; global statements and the macro language still are),
    `SYSERR`/`SYSCC` are set and the result has `status = "error"`, the
    ERROR lines in `$log` and WORK as the failing step leaves it.
    `"abort"` stops with the classed R condition instead. Features
    sasonr does not support (`sasonr_unsupported`) always stop the run:
    they are not errors of the program.

  - session:
    
    A session from `sas_session()`: the program runs as one more
    submission to it (WORK, macro variables, user formats, options and
    titles of earlier submissions are visible; `work` data sets are
    added to its WORK). `NULL` (the default) runs in a fresh session
    that is discarded afterwards.

## Value

A `sasonr_result`: `$log` (the log: the program lines with the NOTEs,
WARNINGs, ERRORs and PUT output; see `sas_log()`), `$log_events` (a
tibble of the log events), `$listing` (procedure output: the lines of
the listing file, each page headed by the page break of the FORMDLIM=
option, a line of that character between two lines with one blank, or a
form feed at the start of its first line under `FORMDLIM=''`), `$ods` (a
`sas_ods` object whose `@tables` hold the ODS tables of the procedure
output in output order; in strict mode the PROC FREQ statistic tables
whose full-precision values are not supported yet are left out, their
names in `$ods_left_out` (a character vector, empty when none are left
out)), `$ods_left_out` (the left-out table names as a character vector),
`$work` (output data sets with trailing blanks removed and column names
in display case, as `sas_work()` gives them), `$translation` (the R code
of each step, as `sas_translate()` gives it; it is laid out the first
time `$translation` is read), `$macro_vars` (global macro variables),
`$status` (`"ok"` or `"error"`), `$errors` (the ERROR messages) and
`$error_line` (SAS line of the first ERROR). With a `session`, `$log`,
`$log_events`, `$listing`, `$translation`, `$status` and `$errors`
describe this submission, `$work` and `$macro_vars` the whole session.
Printing the result shows the log, the listing and the WORK data sets,
and the HTML document in the viewer when R runs interactively with one;
`options(sasonr.print = )` chooses the parts
([sasonr\_print](https://kaipingyang.github.io/sasonr/reference/sasonr_print.md)).
The result keeps its laid-out translation in an environment, so
`identical()` of two results is `FALSE`: compare their `$work` and
`$log` instead.

## Timing

With `options(sasonr.timing = TRUE)` the result also has `$timing`, a
tibble with one row per step (a DATA step, a PROC step, or one statement
of PROC SQL) and a last row `"(end of run)"`. Its columns:

|             |                                                                                         |
| ----------- | --------------------------------------------------------------------------------------- |
| Column      | Content                                                                                 |
| `step`      | row number                                                                              |
| `line`      | SAS line where the step starts                                                          |
| `kind`      | `"DATA"`, `"PROC SORT"`, `"PROC SQL CREATE_TABLE"` ...                                  |
| `level`     | `"L1"`, `"L2"` or `"L3"` for a DATA step, `"PROC"`, `"SQL"`                             |
| `translate` | macro processing, parsing and translating the step, and the global statements before it |
| `read`      | reading the members of permanent libraries (`LIBNAME`) the step reads                   |
| `execute`   | running the step (for PROC SQL: building and running its query)                         |
| `write`     | writing the members of permanent libraries the step wrote                               |
| `log`       | the log messages, the listing and the other end-of-step work                            |
| `total`     | the sum of the five times                                                               |

Times are elapsed seconds. The rows add up to the time of the whole run.
A member that a step reads again is read from memory, so its `read` time
is about zero. When the option is off (the default) sasonr measures
nothing and the result has no `$timing`.

## Examples

``` r
res <- sas_run(
  "
data class;
  input name $ age;
  length group $ 5;
  if age >= 13 then group = 'teen'; else group = 'child';
  datalines;
Alice 12
Bob 14
;
run;
proc print data=class; run;
"
)
res$work$class
#> # A tibble: 2 × 3
#>   name    age group
#>   <chr> <dbl> <chr>
#> 1 Alice    12 child
#> 2 Bob      14 teen 
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> Obs    name     age    group
#> 
#>  1     Alice     12    child
#>  2     Bob       14    teen

# a program file
f <- tempfile(fileext = ".sas")
writeLines("data a; x = 1; run;", f)
sas_run(file = f)$work$a
#> # A tibble: 1 × 1
#>       x
#>   <dbl>
#> 1     1

# the time of each step
old <- options(sasonr.timing = TRUE)
res <- sas_run(
  "data a; do i = 1 to 3; output; end; run;
proc sort data=a; by descending i; run;"
)
res$timing
#> # A tibble: 3 × 10
#>    step  line kind       level translate    read execute   write     log   total
#>   <int> <int> <chr>      <chr>     <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>
#> 1     1     1 DATA       L2      0.0340  0       0.01000 0       0.00100 0.0450 
#> 2     2     2 PROC SORT  PROC    0.00700 0.00200 0.00300 0.00100 0.0190  0.0320 
#> 3     3    NA (end of r… NA      0       0       0       0       0.00400 0.00400
options(old)
```
