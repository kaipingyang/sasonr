# How sasonr's functions are organised

sasonr and its function-layer package `sasonr.functions` export several
hundred functions. They fall into a few families. Each family has a name
prefix and its own article.

## Which family to use

| you want to …                           | use                                                     | article                                                                                                    |
| --------------------------------------- | ------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------- |
| run a SAS program, or translate it to R | `sas_run()`, `sas_translate()`, `sas_session()`         | [Running, translating and sessions](https://kaipingyang.github.io/sasonr/articles/family-run.md)           |
| read or edit a translated script        | the step verbs `sas_data_step()`, `sas_proc_step()`, …  | [The steps of a script](https://kaipingyang.github.io/sasonr/articles/family-steps.md)                     |
| write R code with SAS value rules       | `sas_eq()`, `sas_if_else()`, `sas_first()`, …           | [The SAS language in R code](https://kaipingyang.github.io/sasonr.functions/articles/family-language.html) |
| call a SAS function from R              | `sas_fn_<name>()`                                       | [SAS functions](https://kaipingyang.github.io/sasonr.functions/articles/family-functions.html)             |
| format or read values with SAS formats  | `sas_fn_putn()`, `sas_fn_inputn()`                      | [Formats and informats](https://kaipingyang.github.io/sasonr.functions/articles/family-formats.html)       |
| send output to a destination            | `sas_ods_open()`, `sas_ods_listing()`, `sas_ods_html()` | [ODS destinations](https://kaipingyang.github.io/sasonr/articles/family-ods.md)                            |
| run a procedure on a data frame         | `sas_proc_<name>()`                                     | [Procedures](#procedures) below                                                                            |

## The families

| family               | prefix or names                                                                                                                               | what it is                                            |
| -------------------- | --------------------------------------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------- |
| Run and sessions     | `sas_run()`, `sas_translate()`, `sas_check()`, `sas_script()`, `sas_session()`, `sas_work()`                                                  | entry points and the state of a session               |
| Steps                | `sas_data_step()`, `sas_proc_step()`, `sas_options()`, `sas_title()`, `sas_footnote()`, `sas_libname()`, `sas_data_output()`, `sas_dataset()` | one call per SAS step or global statement             |
| SAS language         | `sas_eq()`, `sas_add()`, `sas_true()`, `sas_na()`, `sas_if_else()`, `sas_select()`, `sas_expr()`, `sas_first()`, `sas_retain()`               | SAS operators, values and control flow as R functions |
| SAS functions        | `sas_fn_<name>()`                                                                                                                             | one R function per SAS function, e.g. `sas_fn_scan()` |
| Formats              | `sas_fn_put*()`, `sas_fn_input*()`, `sas_fmt_factor()`, `sas_fmt_labelled()`                                                                  | formatted values and reading text                     |
| Procedures           | `sas_proc_<name>()`, `sas_<proc>_options()`                                                                                                   | a SAS procedure on a data frame                       |
| ODS                  | `sas_ods_<destination>()`, `sas_ods_open()`, `sas_ods_close()`                                                                                | listing, HTML and ODS OUTPUT data sets                |
| Log, results and IDE | `sas_log()`, `sas_results()`, `sas_view()`, `sasonr_tidy_log()`                                                                               | the log, the results page, the IDE integration        |
| Front end            | `sas_lex()`, `sas_parse()`, `sas_analyze()`                                                                                                   | lexer, parser and analysis, for developers            |

The prefix tells you what a name is:

  - `sas_fn_<name>()` is always a SAS function.
  - `sas_proc_<name>()` is always a SAS procedure.
  - `sas_<proc>_options()` builds the options of the PROC statement.
  - `sas_ods_<destination>()` returns the output of one ODS destination.
  - `sas_rt_*()` functions are internal. Translated code may call them,
    but their names and arguments change without notice.

## Procedures

Every procedure has one function, `sas_proc_<name>()`. It takes a data
frame and returns a result object. The arguments follow the statements
of the procedure:

| SAS                             | R                                                                   |
| ------------------------------- | ------------------------------------------------------------------- |
| `PROC MEANS DATA=adlb NOPRINT;` | `sas_proc_means(adlb, options = sas_means_options(noprint = TRUE))` |
| `CLASS arm;`                    | `class = arm`                                                       |
| `VAR aval;`                     | `var = aval`                                                        |
| `OUTPUT OUT=m MEAN=m_aval;`     | `output = sas_means_output(out = "m", mean = m_aval)`               |

Inside a session, the same call is a step: `sas_proc_step(s,
sas_proc_means(data = "adlb", ...))`.

Read more:

  - [Overview: forms and
    results](https://kaipingyang.github.io/sasonr/articles/procedures.md)
  - [PROC
    MEANS](https://kaipingyang.github.io/sasonr/articles/guide-proc-means.md),
    [PROC
    PRINT](https://kaipingyang.github.io/sasonr/articles/guide-proc-print.md),
    [PROC
    SORT](https://kaipingyang.github.io/sasonr/articles/guide-proc-sort.md),
    [PROC
    TRANSPOSE](https://kaipingyang.github.io/sasonr/articles/guide-proc-transpose.md),
    [PROC
    RANK](https://kaipingyang.github.io/sasonr/articles/guide-proc-rank.md),
    [PROC
    FREQ](https://kaipingyang.github.io/sasonr/articles/guide-proc-freq.md),
    [PROC
    TABULATE](https://kaipingyang.github.io/sasonr/articles/guide-proc-tabulate.md),
    [PROC
    UNIVARIATE](https://kaipingyang.github.io/sasonr/articles/guide-proc-univariate.md),
    [PROC
    COMPARE](https://kaipingyang.github.io/sasonr/articles/guide-proc-compare.md),
    [PROC
    FORMAT](https://kaipingyang.github.io/sasonr/articles/guide-proc-format.md),
    [PROC
    CONTENTS](https://kaipingyang.github.io/sasonr/articles/guide-proc-contents.md),
    [PROC DATASETS, APPEND,
    DELETE](https://kaipingyang.github.io/sasonr/articles/guide-proc-datasets.md)

## Log, results and the IDE

`sas_log()` prints the log of a run. `sas_results()` writes the results
page of a session. The IDE functions and add-ins are described in [IDE
integration](https://kaipingyang.github.io/sasonr/articles/ide-integration.md).

The full list of functions is in the [sasonr.functions
Reference](https://kaipingyang.github.io/sasonr.functions/reference/index.html).
On this site, [The SAS language in R
code](https://kaipingyang.github.io/sasonr/articles/family-language.md)
keeps `sas_expr()` and the session-based DATA step helpers, and [Formats
and
informats](https://kaipingyang.github.io/sasonr/articles/family-formats.md)
keeps PROC FORMAT and its helpers.
