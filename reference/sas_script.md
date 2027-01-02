# The translation of a SAS program as an R script

`sas_script()` turns the result of `sas_translate()` (the translation of
the program, before it runs) or of `sas_run()` (the trace of that run:
the code that ran) into a script: one call of a step verb per SAS step
(`sas_data_step()`, `sas_proc_sort()`, `sas_proc_step()` (with
`sas_proc_sql()` for PROC SQL), `sas_options()`, `sas_title()`,
`sas_global()`, `sas_deferred()`), each running its step in a session
created by `sas_session()`. Printing the object writes the script;
`as.character()` gives its lines.

## Usage

``` r
sas_script(x, log = c("sas", "none"), tidy)
```

## Arguments

  - x:
    
    A `sasonr_translation` (`sas_translate()`) or a `sasonr_result`
    (`sas_run()`).

  - log:
    
    `"sas"` (the default) or `"none"`; see Details.

  - tidy:
    
    Removed: there is one code form; use `log = "none"` for a script
    without log NOTEs and page headers.

## Value

A `sasonr_script`: a list of step nodes, each with `verb`, `lang` (the
call that runs the step), `text` (its R text), `sas` (the SAS text),
`sas_lines` (its SAS lines), `macro_stack` (empty list), `include`
(NULL), `kind` (`"static"`, `"deferred"` or `"traced"`) and `comments`
(the SAS comments of the step: `lines` (the R comment lines), `line`,
`position` (`"leading"` or `"trailing"`) and `place` (`"step"`: above
the step verb, `"body"`: above the line of the generated code of the
statement, `"after"`: below the last step)). Its attribute `gaps` is the
gap table: a data frame with a row per step kept as SAS text
(`sas_global()`, `sas_deferred()`): `kind`, `name` and its first SAS
`line`.

## Details

Each DATA step is written as the R code sasonr generated for it,
unchanged, inside `sas_data_step()`. A PROC SORT or PROC MEANS step
shows only the options and statements the program gave; a PROC SQL step
shows its SQL text and its options; other PROC steps keep their SAS
text. In a translation, macro code whose result depends on values known
only at run time (CALL SYMPUT, PROC SQL INTO:, `%SYSFUNC`, automatic
macro variables) is kept as SAS text in `sas_deferred()`, which runs it
through the macro processor; a trace has no such steps, but it is valid
for the data of that run only.

SAS comments (`/* ... */` and `* ... ;`) are kept as R comment lines: a
comment on the line where a statement ends belongs to that statement,
any other comment to the next statement. Comments of the first statement
of a step go above the step verb; comments of a later statement of a
DATA step go above the line of the generated code for that statement, or
above the step when there is no such line. Macro comments (`%* ... ;`)
and comments in macro definitions or in code a macro generates are not
copied.

A step a macro generated is written as R code like any other step; a
comment above it names the macro call (`# macro call, SAS line 12:
%derive(in = dm)`). Only the macro definitions and the macro code that
depends on run-time values stay SAS text.

`log` chooses what the script writes besides the data: `"sas"` (the
default) the log, as `sas_run()` writes it; `"none"` the code without
what only the log needs, in a session without the log NOTEs of the steps
and without page headers (`sas_session(log = "none")`):

  - PROC steps, OPTIONS and TITLE statements have no `.sas_src`; a
    comment names their program lines (`# SAS lines 12-14`);

  - the run-time calls of a DATA step have no `.at` argument (the line
    and column of their log messages);

  - a DATA step keeps its `.sas_src`: its SAS text gives the variable
    attributes of its output data sets.

The data sets are the same in both.

## Examples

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
sas_script(tr)
#> # Translation of the SAS program, written by sasonr.
#> library(sasonr)
#> 
#> s <- sas_session(work = list(a = a))
#> 
#> s |>
#>   sas_data_step(
#>     data = "b",
#>     set = "a",
#>     \(df) {
#>       # ---- DATA B (SAS line 2) -- level L1
#>       # L1: no cross-row state
#>       df |>
#>         dplyr::mutate(y = sas_mul(x, 2, .at = c(4L, 9L))) |>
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
#> s |>
#>   sas_proc_step(
#>     sas_proc_sort(data = "b", by = desc(y)),
#>     .sas_src = sas_src(6L, r"(proc sort data=b; by descending y; run;)")
#>   )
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
