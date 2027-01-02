# Running, translating and sessions

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

sasonr has three entry points.

| function          | what it does                                                 |
| ----------------- | ------------------------------------------------------------ |
| `sas_run()`       | runs a SAS program and returns WORK, the log and the output  |
| `sas_translate()` | translates a SAS program into an R script and runs it        |
| `sas_check()`     | lists the features of a program that sasonr does not support |

## Run a program

`sas_run()` takes the program as a string, or a file with `file =`. The
data sets of WORK come back as data frames.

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
"
)
# the data set WORK.CLASS
res$work$class$group
#> [1] "child" "teen"
# "child" "teen"
```

`sas_log()` prints the log of the run.

``` r
sas_log(res, echo = FALSE)
#> NOTE: The data set WORK.CLASS has 2 observations and 3 variables.
```

## Translate a program

`sas_translate()` gives an R script for the program. `sas_script()`
prints it. Use `log = "none"` for a script without the log bookkeeping.

``` r
tr <- sas_translate(
  "
data b;
  set a;
  y = x * 2;
run;
proc sort data=b; by descending y; run;
",
  work = list(a = data.frame(x = c(1, 3, 2)))
)
sas_script(tr, log = "none")
#> # Translation of the SAS program, written by sasonr.
#> library(sasonr)
#> 
#> s <- sas_session(work = list(a = a), log = "none")
#> 
#> s |>
#>   sas_data_step(
#>     data = "b",
#>     set = "a",
#>     \(df) {
#>       # ---- DATA B (SAS line 2) -- level L1
#>       # L1: no cross-row state
#>       df |>
#>         dplyr::mutate(y = sas_mul(x, 2)) |>
#>         sas_data_output("b", keep = c("x", "y"))
#>     },
#>     .sas_src = sas_src(
#>       2:5,
#>       r"(data b;
#>   set a;
#>   y = x * 2;
#> run;)"
#>     )
#>   )
#> 
#> # SAS line 6
#> s |> sas_proc_step(sas_proc_sort(data = "b", by = desc(y)))
```

The [steps
article](https://kaipingyang.github.io/sasonr/articles/family-steps.md)
explains the calls of the script.

## Check a program first

`sas_check()` reads a program without running it. It reports the
statements, functions and options that sasonr cannot run.

``` r
chk <- sas_check(
  "
data a; x = 1; run;
proc rank data=a out=b; var x; run;
"
)
# every feature of this program is supported
chk
#> No unsupported features found.
```

## Sessions

A session keeps WORK, macro variables, titles and options from one run
to the next. Pass it to `sas_run()` with `session =`.

``` r
s <- sas_session()
res <- sas_run("data a; x = 1; run; %let n = 3;", session = s)
res <- sas_run("data b; set a; y = x * &n; run;", session = s)
# Y is X times the macro variable N
res$work$b$y
#> [1] 3
# 3
```

The accessors read the state of a session:

| function                                       | returns                                           |
| ---------------------------------------------- | ------------------------------------------------- |
| `sas_work()`                                   | the WORK data sets as a named list of data frames |
| `sas_work_add()`                               | adds data frames to WORK                          |
| `sas_macro_vars()`                             | the macro variables                               |
| `sas_macro_symget()`, `sas_macro_symget_num()` | one macro variable, as text or as a number        |
| `sas_meta()`                                   | the attributes of the WORK data sets              |
| `sas_log()`                                    | the log so far                                    |
| `sas_session_close()`                          | closes the session                                |

``` r
# the macro variable N
sas_macro_vars(s)$n
#> [1] "3"
# "3"
names(sas_work(s))
#> [1] "a" "b"
# "a" "b"
sas_session_close(s)
```

## Write WORK to files

`sas_export_work()` writes every WORK data set to a CSV file.

``` r
res <- sas_run("data a; x = 1.5; y = 'b'; run;")
out <- file.path(tempdir(), "work_csv")
sas_export_work(res, out)
readLines(file.path(out, "A.csv"))
#> [1] "x,y"   "1.5,b"
```

## Strict mode

By default sasonr stops when a program uses a feature whose results are
approximate in the last digits. `options(sasonr.strict = FALSE)` runs
such programs and lists the features in a NOTE at the end of the log.
See `?sasonr_strict`.
