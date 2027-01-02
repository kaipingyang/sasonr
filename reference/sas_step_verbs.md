# Run one SAS step in a session

The verbs of a script written by `sas_script()`. Each takes a session
from `sas_session()`, runs one step in it as `sas_run()` does (the log,
the listing, WORK and the macro variables of the session change), and
returns the session invisibly, so the calls can be chained with `|>`.

## Usage

``` r
sas_data_step(
  session,
  data,
  fn,
  .sas_src = NULL,
  level = NULL,
  set = NULL,
  merge = NULL,
  by = NULL,
  end = NULL,
  dow = FALSE,
  .expect_cols = NULL
)

sas_global(session, .sas_src)

sas_deferred(session, .sas_src)

sas_macro_let(session, ...)

sas_step_error(session, outputs = character(), .sas_src)

sas_macro_put(session, text, line = 1L, .sas_src = NULL, resolve = TRUE)

sas_macro_eval(text)

sas_macro_evalf(text, conversion = NULL)

sas_macro_symexist(session, name)

sas_macro_symdel(session, name, nowarn = FALSE)
```

## Arguments

  - session:
    
    A session from `sas_session()`.

  - data:
    
    The output data sets of the DATA step (for the reader; the SAS text
    names them).

  - fn:
    
    A function of `work` whose body is the code of the step.

  - .sas\_src:
    
    The SAS source of the step or statement, `sas_src()`: its program
    lines and text (required for `sas_data_step()` with a function of
    `work`, for `sas_global()`, `sas_deferred()` and `sas_step_error()`;
    for the others it gives the line numbers of the log).

  - level:
    
    `NULL` (the level of the translation) or `"L3"` (the step ran row by
    row).

  - set, merge, by, end, dow:
    
    The procedure form of the DATA step (its declared inputs): the data
    sets of its SET or MERGE statement (names or `sas_dataset()`), its
    BY variables, the END= variable of SET, and `dow = TRUE` for a DO
    UNTIL (LAST.x) loop around SET and BY (one output row per BY group).
    With them `fn` is a function of one data frame: its
    `sas_data_output()` calls write the output data sets (without one,
    every row it returns goes to every data set of `data`;
    `sas_data_output()`). In the form, `.sas_src` is optional: without
    it the step writes its log messages without line, column and source
    echo, and a data error is reported by its NOTE and an R warning
    (class `sasonr_data_error`) instead of the values of the variables.
    
    **Character values keep their trailing blanks** in the function (a
    variable of length 8 holds `"AB "`): compare them with `sas_eq()`,
    not `==`, which counts the blanks (a warning says so when the
    function uses `==` or `!=` on a character column).
    
    Without `.sas_src` the output columns are the input variables, then
    the new ones in the order the function makes them; a LENGTH or other
    statement placed before SET in the SAS program, which puts new
    variables first, cannot be written that way.
    
    With `dow = TRUE` the function computes the values of each BY group
    (`dplyr::summarise(.by = )`); the other variables take the values of
    the last row of the group. Written by hand outside a step, the same
    result is `dplyr::mutate(.by = ) |> dplyr::slice_tail(n = 1, by =
    c(...))`.
    
    `sas_script()` writes a DATA step in this form when it reads one
    data set with SET, or several with MERGE and BY, in one statement at
    its top (or in a DOW loop), and runs as whole vectors; `sas_run()`
    runs the same function. Such a function is the translation of
    `.sas_src`: it reads the variables by their lower-case names and its
    log messages carry their places. Edited, it runs as a function
    written by hand: display names, messages without places, never a
    re-run from `.sas_src`.

  - .expect\_cols:
    
    The variables the DATA step's declared inputs must have; a missing
    expected variable is an ERROR before the step runs.

  - ...:
    
    For `sas_macro_let()`: global macro variables as `name = value` (a
    string; `NULL` deletes the variable, as %SYMDEL does).

  - outputs:
    
    The names of the data sets the stopped step leaves in WORK
    (`character()`: none).

  - text:
    
    The lines a macro invocation wrote with %PUT.

  - line:
    
    The program line of the macro invocation.

  - resolve:
    
    Resolve macro references in `text`.

  - conversion:
    
    `NULL` or a conversion name for the macro expression.

  - name:
    
    A macro variable name (possibly a vector).

  - nowarn:
    
    Suppress the WARNING for a variable that does not exist.

## Value

The session, invisibly.

## Details

  - `sas_data_step()` runs the R code of `fn` (the code sasonr generated
    for the DATA step of `.sas_src`) in place of its translation; the
    SAS text gives the variable attributes of the output data sets and
    the log. When vectorised code meets a data error the step is run
    again row by row from its SAS text, as in `sas_run()`.

  - The PROC verbs (PROC DATASETS, APPEND, DELETE) take R arguments
    (their own page,
    [sas\_proc\_verbs](https://kaipingyang.github.io/sasonr/reference/sas_proc_verbs.md));
    PROC SORT, MEANS, SUMMARY, UNIVARIATE, FREQ, TABULATE, COMPARE,
    CONTENTS, TRANSPOSE, RANK, PRINT and FORMAT steps are
    `sas_proc_step()` with the call of the procedure form
    (`sas_proc_sort()`, `sas_proc_means()`, `sas_proc_univariate()`,
    `sas_proc_freq()`, `sas_proc_tabulate()`, `sas_proc_compare()`,
    `sas_proc_contents()`, `sas_proc_transpose()`, `sas_proc_rank()`,
    `sas_proc_print()`, `sas_proc_format()`); a PROC SQL step is
    `sas_proc_step()` with `sas_proc_sql()`.

  - `sas_macro_put()`: in the trace of a run, the log lines a macro
    invocation wrote while it was expanded (outside its steps): %PUT
    output and the MLOGIC, MPRINT and SYMBOLGEN lines.

  - `sas_macro_let()`: global macro variables that macro code set on a
    line the script runs as translated R code (a macro call inside a
    step, or open code that shares its line with a step), so that later
    steps see them.

  - `sas_global()`: a global statement from its source (OPTIONS, TITLE,
    FOOTNOTE and LIBNAME have verbs with R arguments: `sas_options()`).

  - `sas_deferred()`: a step kept as its SAS text (source with macro
    code, or a PROC step whose R call the translation does not write),
    run through the macro processor as in a program (a PROC SQL step
    runs each statement as soon as it is complete).

  - `sas_step_error()`: a step (or global statement) that stops with an
    ERROR, as its source: its text does not parse or does not compile,
    so it has no R call. It writes the ERROR messages, starts
    syntax-check mode where the step does, and leaves the data sets of
    `outputs` in WORK: a new one with 0 observations (its variables as
    the step compiled them), one that already exists as it was. It runs
    with the batch error handling whatever `options(sasonr.on_error)`
    says. The call fails when the source does not stop with an ERROR, or
    leaves other data sets; a PROC SQL step is not taken (an ERROR in
    one of its statements does not stop it; use `sas_proc_step(s,
    sas_proc_sql(sql))`).

A script is one program: syntax-check mode, once started, carries over
from one verb to the next in the session, so the steps after an ERROR
are checked but not run, as in `sas_run()`. A printed script marks such
a DATA step with a comment. A `sas_run()` on the session is a program of
its own: it starts outside syntax-check mode, and so do the verbs after
it.

## Examples

``` r
s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
s |> sas_proc_step(sas_proc_sort(data = "a", out = "b", by = desc(x)))
s |>
  sas_proc_step(sas_proc_means(
    data = "b",
    options = sas_means_options(noprint = TRUE),
    var = x,
    output = sas_means_output(out = "m", mean = xm)
  ))
sas_work(s)$m
#> # A tibble: 1 × 3
#>   `_TYPE_` `_FREQ_`    xm
#>      <dbl>    <dbl> <dbl>
#> 1        0        3     2
# a step that stops with an ERROR: B2 is left with 0 observations, and the
# step after it is checked but not run
s |> sas_step_error(outputs = "b2", .sas_src = sas_src(1L, "data b2; set a; y = ; run;"))
s |> sas_proc_step(sas_proc_sort(data = "a", out = "c", by = x))
nrow(sas_work(s)$c)
#> [1] 0
```
