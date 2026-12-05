# Architecture

sasonr treats SAS as the only source language and R as the execution
engine. Nothing is translated “once and handed over”: the SAS program is
parsed and executed every time, and the generated R code can be
inspected.

This article describes the parts of the package and how a program flows
through them.

## Overview

[![The architecture of sasonr: a SAS program passes through the front
end (macros, lexer, parser, syntax tree) and the translation (analysis
and intermediate representation; the DATA step at levels L1, L2 or L3,
PROC SQL on DuckDB, procedures computed in R). The engine runs the
generated code, and the step layer finishes every step: it takes a
snapshot of the session, runs the procedure form, merges the result
object into the session and writes the log, the listing and the ODS
output. The session keeps the state between steps. The outputs are the
log, the listing, the HTML and RTF documents and the data
sets.](figures/architecture.svg)](https://kaipingyang.github.io/sasonr/articles/figures/architecture.svg "Open the figure on its own to zoom in")

The figure has five parts:

  - **Front end**: the macro processor, the lexer and the parser turn
    SAS text into one syntax tree per step.
  - **Translation**: each step becomes R code. The DATA step becomes
    dplyr code or a row loop, PROC SQL runs on DuckDB, and the other
    procedures are computed in R.
  - **Execution**: the engine runs the code; the step layer finishes
    every step in the same way.
  - **Session**: the state that carries over from one step to the next.
  - **Output**: the log, the listing, the HTML and RTF documents and the
    data sets.

Select the figure to open it on its own, for example to zoom in on a
phone.

Text version of the figure

    SAS program text
       │
       ▼
    Macro processor ──────────────── macro symbol tables, macro definitions (session)
       │  expands %LET, %IF, %DO, &x into SAS text; yields one complete step at
       │  a time. After the step runs, CALL SYMPUT(X) and SQL INTO: values are
       │  written back before expansion continues (expansion and execution
       │  interleave).
       ▼
    Lexer: a state machine; text → tokens (line, column, kind; comments and
       │   blanks kept, so the tokens give the source back exactly)
       ▼
    Parser: recursive descent for statements, Pratt parser for expressions
       │   (SAS operator precedence: comparison chains, IN, MIN/MAX, ...)
       ▼
    Syntax tree: one per step (DATA, PROC SQL, PROC MEANS, ...), kept as written
       ├──► sas_check(): lists every unsupported feature before anything runs
       ▼
    Analysis: types and lengths, readers (SET / MERGE / INPUT), BY, arrays
       ▼
    Intermediate representation: declarations in slots (KEEP, LENGTH, RETAIN,
       │   BY, ...), executable statements as a control-flow graph
       ▼
    Translation of the step
       ├─ DATA step: L1 / L2 dplyr pipelines, or L3 an explicit row loop (PDV)
       ├─ PROC SQL : own SQL parser, DuckDB for joins and grouping
       └─ other procedures: the procedure registry, computation in R
       │   (the same code is shown by sas_translate() and sas_script())
       ▼
    Engine: runs the step's code with the run-time helpers
       │   (sas_f_*() functions, fixed-length character values, missing values,
       │   NOTEs, _ERROR_; a vectorised step that meets a data error is re-run
       │   row by row)
       ▼
    Step layer: snapshot ─► computation ─► merge ─► close
       │   a procedure: settings snapshot ─► procedure form ─► result object
       │   close: output data sets, end-of-step NOTEs, listing, ODS, SYSERR
       ▼
    Session (R6 SasSession): WORK and column attributes, macro symbols, options,
       │   TITLE lines, format catalog, ODS destinations, log and listing
       ▼
    Output: log events      → the log (plain, coloured, HTML)
            ODS tables      → the listing, the HTML document, the RTF document,
                              ODS OUTPUT data sets
            data sets       → WORK, OUT= data sets

## Front end

The front end reads SAS text and builds one syntax tree per step.

  - **Macro processor.** It expands `%LET`, `%IF`, `%DO`, macro calls
    and `&x` references into SAS text and hands over one complete step
    at a time. After the step has run, the values that the step set
    (CALL SYMPUTX, PROC SQL `INTO:`) are in the session before expansion
    goes on. Expansion and execution therefore interleave, as the macro
    language requires.
  - **Lexer.** A hand-written state machine turns the text into tokens
    with their line and column. Comments and blanks are kept, so the
    tokens give the source back exactly. The positions are the ones the
    log shows.
  - **Parser.** Statements are parsed by recursive descent, expressions
    by a Pratt parser with the operator precedence of the SAS language
    (comparison chains, `IN`, `MIN` and `MAX`, …).
  - **Syntax tree.** One tree per step, kept as written. `sas_parse()`
    and `sas_lex()` return the tree and the tokens; `sas_check()` walks
    the trees and lists every unsupported feature before anything runs.

## Translation

The analysis gives every variable its type and length and describes the
readers (SET, MERGE, INPUT), BY groups and arrays. The intermediate
representation holds the declarations of a step in slots (KEEP, LENGTH,
RETAIN, BY, …) and its executable statements as a control-flow graph.

### DATA step compilation levels

What matters is the result of each step, not a replica of the program
data vector. Each step is compiled to the fastest form that gives the
same result as row-by-row execution:

| Level  | Used when                                                                                                                | Generated code                                          |
| ------ | ------------------------------------------------------------------------------------------------------------------------ | ------------------------------------------------------- |
| **L1** | no cross-row state                                                                                                       | `dplyr::mutate()`, `filter()`, `select()`               |
| **L2** | recognised patterns: BY groups with `FIRST.`/`LAST.`, `RETAIN` accumulators, baseline carry-forward, unconditional `LAG` | grouped vectorised code                                 |
| **L3** | anything else (conditional `LAG`, `OUTPUT` to several data sets, `DO` loops creating rows, …)                            | an explicit row loop over the program data vector (PDV) |

The level is decided by data-flow facts on the control-flow graph. If a
vectorised step meets a condition that needs row-by-row diagnostics (for
example invalid data that sets `_ERROR_`), it is re-run as L3.
`sas_run(code, level = "L3")` asks for the row loop in every step.

### PROC SQL

sasonr parses PROC SQL with its own parser, so the SAS rules for names,
missing values, formats and the log apply. DuckDB runs the joins and the
grouping. The connection belongs to the session: it opens on first use
and closes with the session.

### Other procedures

Each procedure is an entry in the procedure registry. An entry names the
computation, the ODS tables the procedure writes and the listing
template of each table. The computation is written in R; it takes a data
frame and the settings and returns a result object.

## Running a step

The **engine** runs the code of one step. The code calls two kinds of
functions:

  - **The value layer**: public functions with SAS value semantics and
    no hidden state. They are the SAS functions (`sas_f_*()`) and the
    SAS operators and value rules: comparisons (`sas_eq()`), logic
    (`sas_and()`, `sas_true()`), arithmetic (`sas_add()`, `sas_div()`),
    concatenation (`sas_concat()`), FIRST./LAST. (`sas_by_first()`),
    LAG/DIF over a whole vector (`sas_f_lag()`) and the value of a
    character variable (`sas_as_char()`). You can call them in your own
    R code; they give the same values there.
  - **Run-time helpers** (`sas_rt_*()`, internal): everything that
    touches the session, the log or the program data vector, such as
    readers, loops, hash objects, the queue of each LAG call and the
    places of the NOTEs. The arithmetic operators of translated code
    record the place of their NOTEs, so it calls `sas_rt_arith()` and
    `sas_rt_div()`: the same computation as `sas_add()` and `sas_div()`,
    with the place.

Every call of the value layer passes one checker. Inside a step a data
error (division by 0, an invalid argument) is a NOTE in the log; in
plain R it is a warning of class `sasonr_data_error`.

The **step layer** then finishes every DATA and PROC step in the same
way. A step has four parts:

1.  **Snapshot**: the input is read with its data set options and WHERE,
    and the observations read are counted for the log.
2.  **Computation**: the DATA step body, or the procedure.
3.  **Merge**: a procedure result is written into the session: its
    output data sets, macro variables and messages.
4.  **Close**: the output data sets in syntax-check mode or of a stopped
    step, the end-of-step log (compile NOTEs, data set NOTEs, the
    procedure’s NOTEs), the listing, the ODS destinations, `SYSERR` and
    the column attributes of the new data sets.

`sas_run()`, `sas_proc_step()` and `sas_data_step()` all run their steps
through this layer, so a step writes the same log and data sets
whichever way it is started.

## Procedures in two forms

A procedure such as PROC MEANS has two forms.

**The procedure form** is a function on a data frame. It needs no
program and no session:

``` r
adlb |> sas_proc_means(stats = c(n, mean), class = arm, var = aval)
```

  - Its first argument is the data frame. The statements of the step are
    arguments in step order (`class`, `var`, `output`, `where`, …).
  - The options of the PROC statement are one argument, built by a
    constructor such as `sas_means_options(nway = TRUE)`. An option that
    is not implemented is not an argument, so it fails.
  - `.settings` holds what the procedure reads from its context:
    `sas_settings()` gives LINESIZE, PAGESIZE, CENTER, the user formats,
    the pending ODS OUTPUT requests, ODS TRACE and the TITLE lines. The
    default is the SAS defaults. `sas_settings(s)` takes a snapshot of
    session `s`; a settings value never changes once made.
  - It returns a **result object**: a plain value that records one step.
    It holds the ODS tables, the output data sets, the listing, the
    messages and the call. `as_tibble()` and `sas_tables()` give the
    tables as ODS OUTPUT data sets, `sas_out()` an output data set, and
    `sas_log()`, `sas_listing()` and `sas_html()` the printed parts.

**The step form** runs the same call as a step in a session:

``` r
s |> sas_proc_step(sas_proc_means(data = "adlb", class = arm, var = aval))
```

  - `data = "adlb"` names a WORK member. `sas_proc_step()` replaces it
    by the data frame from WORK, with its column attributes.
  - It adds `.settings = sas_settings(s)`, runs the procedure form and
    merges the result into the session, through the step layer.

| Procedure                                                                | Procedure form                            | Step form                                                                         |
| ------------------------------------------------------------------------ | ----------------------------------------- | --------------------------------------------------------------------------------- |
| MEANS, SUMMARY, FREQ, UNIVARIATE, TABULATE, COMPARE, CONTENTS, TRANSPOSE | `sas_proc_<name>(df, ...)`                | `sas_proc_step(s, sas_proc_<name>(data = "member", ...))`                         |
| SORT, PRINT                                                              | (`sas_sort_df()` for SORT)                | `sas_proc_sort(s, ...)`, `sas_proc_print(s, ...)`                                 |
| SQL                                                                      |                                           | `sas_proc_sql(s, sql)`                                                            |
| FORMAT                                                                   | `sas_proc_format(...)` (a format catalog) | `sas_proc_step(s, sas_proc_format(...))`                                          |
| DATASETS, APPEND, DELETE                                                 |                                           | `sas_proc_datasets(s, ...)`, `sas_proc_append(s, ...)`, `sas_proc_delete(s, ...)` |
| any other step                                                           |                                           | `sas_proc(s, .sas_src)` with the SAS text of the step                             |

When `sas_run()` meets a step of a procedure with a procedure form, it
runs the same computation as `sas_proc_step()`.

### Printing a result

A result is printed when it is printed, never as a side effect of the
call. Typing its name shows the log, the listing, one line per data set
written, and the HTML document in the viewer when R runs interactively
with a viewer. `options(sasonr.print = )` chooses the parts (`"all"`,
`"html"`, `"listing"`, `"both"`). In knitr and Quarto documents the
result is shown as HTML.

## The session

Everything a SAS program can change lives in one session object
(`SasSession`, an R6 class), never in package-level variables:

| Component        | Contents                                                                                                                                                                                                                                                  |
| ---------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| WORK             | data sets (tibbles), their column attributes (types, lengths, formats, labels), PROC SQL views, `_LAST_`                                                                                                                                                  |
| Libraries        | read-only LIBNAME libraries and the members read from them                                                                                                                                                                                                |
| Format catalog   | user formats and informats from PROC FORMAT                                                                                                                                                                                                               |
| Macro            | global symbol table, local frames, macro definitions, automatic macro variables (`SYSCC`, `SYSERR`, `SQLOBS`, …)                                                                                                                                          |
| Options          | `LINESIZE`, `NOTES`, `SYNTAXCHECK`, the listing layout (`CENTER`, `DATE`, `NUMBER`, `PAGESIZE`, `FORMDLIM`); options whose only implemented value is the SAS default (`YEARCUTOFF=1940`, `ERRORS=20`, `MISSING=.`) are not stored, other values fail loud |
| Titles, filerefs | `TITLE` lines, `FILENAME` assignments                                                                                                                                                                                                                     |
| ODS              | the open destinations (HTML, RTF), ODS TRACE, the ODS OUTPUT requests of the next step                                                                                                                                                                    |
| SQL back end     | the DuckDB connection, opened on first use and closed with the session                                                                                                                                                                                    |
| Log and listing  | the log and listing of all submissions                                                                                                                                                                                                                    |
| Diagnostics      | compile-time NOTEs of the step being translated; run-time state of the step being run (`_ERROR_` flag, data-error NOTEs, missing-value and math-error counters, observations read, PRXPARSE ids)                                                          |

  - `sas_run(code)` creates a throw-away session.
  - `sas_session()` creates one that several `sas_run(code, session =
    s)` calls and step verbs share, one submission after another (each
    submission still starts outside syntax-check mode).
  - `sas_work()`, `sas_meta()`, `sas_macro_vars()`, `sas_log()` and
    `sas_listing()` read a session.

The session holds state; it does not compute. Values such as syntax
trees, translations, settings, ODS tables and result objects are plain
S3 values that never change once made.

The generated step code does not take the session as an argument. The
engine binds the session for the duration of a submission and restores
the previous binding on exit. The run-time helpers that generated code
calls read the bound session. Therefore:

  - two sessions used alternately never see each other’s state;
  - a `sas_run()` nested inside a running step gets its own session
    without disturbing the outer one;
  - a nested submission to the *same* session is refused (it would
    rebind the running submission’s log and macro executor).

### Semantics across submissions

This state does not carry over from one submission to the next:

| State                                     | Behaviour                             |
| ----------------------------------------- | ------------------------------------- |
| Syntax-check mode after an ERROR          | reset at the start of each submission |
| PRXPARSE ids                              | numbered from 1 in each submission    |
| Log line numbers                          | start at 1 in each submission         |
| PROC SQL without `QUIT;`                  | closed at the end of the submission   |
| PROC SQL options (`NUMBER`, `NOPRINT`, …) | reset with each submission            |

### Functions outside a run

Function-layer calls made outside any run (`sas_f_round()` or
`sas_div()` in your own code) have no hidden state: there is no default
session.

  - Their data errors are warnings of class `sasonr_data_error` that
    carry the NOTE.
  - They see no user formats and no filerefs.
  - They use `LINESIZE=132` (or their `.ls` argument).
  - PRXPARSE ids need an explicit session (`sas_f_prxparse(re, session =
    s)`).

The function, format and procedure-option registries are built once at
load time and are never changed by a run.

## Output

The log and the ODS tables are kept as structured values first and
rendered at the end.

  - **Log.** Each NOTE, WARNING and ERROR is an event with its SAS line
    and column. `sas_log()` renders the events as plain text, with
    colours in the console, or as HTML.
  - **Listing.** Each procedure renders its ODS tables as text with the
    listing template of each table. The listing has the layout of
    `NODATE NONUMBER PAGESIZE=MAX`, with `CENTER` or `NOCENTER`. Every
    procedure starts a new page. A page starts with the page break of
    `FORMDLIM=`: a form feed at the start of its first line
    (`FORMDLIM=''`, the default of a session, from the second page on),
    or a line of that character between two lines holding one blank.
    Then come the TITLE lines and one blank line, then the output. New
    sessions start at `NOCENTER`; `options(sasonr.center = TRUE)` starts
    them at `CENTER`.
  - **HTML.** `sas_html()` builds one document from the ODS tables of a
    result, with the same cell text as the listing. The HTML destination
    is open unless the program closes it with `ODS HTML CLOSE;`.
  - **RTF.** Between `ODS RTF FILE=` and `ODS RTF CLOSE;`, the tables go
    to an RTF document.
  - **Data sets.** OUT= data sets and `ODS OUTPUT` data sets go to WORK
    with their column attributes.

A procedure that writes output fails loud in these cases:

  - while `DATE` or `NUMBER` is set;
  - while `FORMDLIM=` has more than one character;
  - with more lines than fit on one page of a finite `PAGESIZE=`;
  - under `CENTER`, for output whose centring is not implemented.

## The translation as a script

The same intermediate representation feeds the executed code and two
readable forms:

  - `sas_translate()` returns the R code of every step without running
    it.
  - `sas_script()` turns a translation, or the trace of a `sas_run()`,
    into an R script: one call of a step verb per SAS step
    (`sas_data_step()`, `sas_proc_step()`, `sas_proc_sort()`,
    `sas_proc_sql()`, …), each with the SAS source it came from. The
    script runs after `library(sasonr)` and writes the same log, listing
    and data sets as the program.

## Fail loud

Every statement, option, function and procedure is either implemented or
rejected with a `sasonr_unsupported` condition that names the feature
and the SAS line. Silent approximation is treated as a bug.

  - The **feature registries** give every function, format and informat
    a status, and every function the contexts in which it is supported
    (DATA step, WHERE, PROC SQL, `%SYSFUNC`).
  - **Strict mode** (`options(sasonr.strict = TRUE)`, the default) stops
    a program that uses a feature whose status is not supported, with a
    `sasonr_strict_error` condition. With `options(sasonr.strict =
    FALSE)` the program runs and the log lists the approximate features
    it used.
  - Procedure options are explicit arguments of the
    `sas_<proc>_options()` constructors; an option that is not one of
    them fails.
  - `sas_check()` lists every unsupported feature of a program in one
    call, without running it.

## Why not keyword mapping or regular expressions

A simpler design would tokenise the program and map each keyword to an R
function. sasonr does map SAS functions to `sas_f_*()` at the end, but
the layers in between are needed because the meaning of SAS code is
rarely local to one keyword:

  - **Context decides the statement.** `IF x;` is a subsetting IF and
    `IF x THEN` a condition; `=` assigns or compares; `PUT` is a
    statement or a function; `set`, `if` and `end` can be variable
    names; `a <= b in (0, 5)` is `a <= (b in (0, 5))`. This needs a
    grammar, not a keyword table.
  - **A DATA step is compiled before it runs.** Types and lengths come
    from the first appearance of a variable, LENGTH, RETAIN and the data
    sets read; the program data vector exists before the first
    observation. A statement-by- statement mapping does not know the
    length of a variable when it meets it.
  - **Many rules are implicit.** Variables read by SET are retained,
    every iteration ends with an implicit OUTPUT, and in a match-merge
    the variables of a data set that has run out of rows in a BY group
    keep their last value. None of this is written in any statement; the
    intermediate representation holds it for the whole step.
  - **Vectorisation needs the whole step.** Only after the data-flow
    analysis shows that no value crosses rows can a step run as
    whole-column dplyr code; a mapping per statement can only produce a
    row loop.
  - **Macros rewrite the program.** What `%IF &n > 0 %THEN ...`
    generates is known only after an earlier step has set `n` with CALL
    SYMPUT, so macro expansion and execution have to interleave.
  - **The log needs positions and structure.** NOTEs give
    `(Line):(Column)` places taken from the tokens; line wrapping and
    syntax-check mode after an ERROR depend on the step structure.
  - **Unsupported features are found before anything runs**, and the
    same intermediate representation feeds the executed code,
    `sas_translate()` and the scripts of `sas_script()`.

SAS syntax is not a regular language either (nested `DO`/`END` blocks,
nested parentheses, operator precedence, macro expansion), so
regex-based translation reaches a ceiling quickly; sasonr is fully
deterministic.
