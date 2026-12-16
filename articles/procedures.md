# Procedures

``` r
library(sasonr)
```

This page lists the procedures sasonr runs and the ways to call each
one. It also explains, once, what a result of a procedure holds and how
to get at its parts. Each procedure has its own guide with its
statements, options and limits.

## The procedures and their forms

A procedure step runs in up to four forms:

  - **Program**: the step is part of a SAS program, and `sas_run()` runs
    the program.
  - **Session**: the step runs in a session from R. The translation of a
    program writes each step in this form.
  - **Data frame**: the procedure runs on a data frame, without a
    session, and returns its result as a value.
  - **Data level**: a function that does the work of the procedure on a
    data frame and returns a data frame.

| Procedure                | Session                                                                           | Data frame                               | Data level | Guide                                                                                                 |
| ------------------------ | --------------------------------------------------------------------------------- | ---------------------------------------- | ---------- | ----------------------------------------------------------------------------------------------------- |
| MEANS, SUMMARY           | `sas_proc_step(s, sas_proc_means(...))`                                           | `sas_proc_means()`, `sas_proc_summary()` |            | [PROC MEANS](https://kaipingyang.github.io/sasonr/articles/guide-proc-means.md)                       |
| FREQ                     | `sas_proc_step(s, sas_proc_freq(...))`                                            | `sas_proc_freq()`                        |            | [PROC FREQ](https://kaipingyang.github.io/sasonr/articles/guide-proc-freq.md)                         |
| TABULATE                 | `sas_proc_step(s, sas_proc_tabulate(...))`                                        | `sas_proc_tabulate()`                    |            | [PROC TABULATE](https://kaipingyang.github.io/sasonr/articles/guide-proc-tabulate.md)                 |
| UNIVARIATE               | `sas_proc_step(s, sas_proc_univariate(...))`                                      | `sas_proc_univariate()`                  |            | [PROC UNIVARIATE](https://kaipingyang.github.io/sasonr/articles/guide-proc-univariate.md)             |
| COMPARE                  | `sas_proc_step(s, sas_proc_compare(...))`                                         | `sas_proc_compare()`                     |            | [PROC COMPARE](https://kaipingyang.github.io/sasonr/articles/guide-proc-compare.md)                   |
| PRINT                    | `sas_proc_step(s, sas_proc_print(...))`                                           | `sas_proc_print()`                       |            | [PROC PRINT](https://kaipingyang.github.io/sasonr/articles/guide-proc-print.md)                       |
| SORT                     | `sas_proc_step(s, sas_proc_sort(...))`                                            | `sas_proc_sort()`                        |            | [PROC SORT](https://kaipingyang.github.io/sasonr/articles/guide-proc-sort.md)                         |
| TRANSPOSE                | `sas_proc_step(s, sas_proc_transpose(...))`                                       | `sas_proc_transpose()`                   |            | [PROC TRANSPOSE](https://kaipingyang.github.io/sasonr/articles/guide-proc-transpose.md)               |
| RANK                     | `sas_proc_step(s, sas_proc_rank(...))`                                            | `sas_proc_rank()`                        |            | [PROC RANK](https://kaipingyang.github.io/sasonr/articles/guide-proc-rank.md)                         |
| FORMAT                   | `sas_proc_step(s, sas_proc_format(...))`                                          | `sas_proc_format()` (a format catalog)   |            | [PROC FORMAT](https://kaipingyang.github.io/sasonr/articles/guide-proc-format.md)                     |
| CONTENTS                 | `sas_proc_step(s, sas_proc_contents(...))`                                        | `sas_proc_contents()`                    |            | [PROC CONTENTS](https://kaipingyang.github.io/sasonr/articles/guide-proc-contents.md)                 |
| DATASETS, APPEND, DELETE | `sas_proc_datasets(s, ...)`, `sas_proc_append(s, ...)`, `sas_proc_delete(s, ...)` |                                          |            | [PROC DATASETS, APPEND, DELETE](https://kaipingyang.github.io/sasonr/articles/guide-proc-datasets.md) |
| SQL                      | `sas_proc_step(s, sas_proc_sql(...))`                                             | `sas_proc_sql()`                         |            | [PROC SQL](https://kaipingyang.github.io/sasonr/articles/guide-sql.md)                                |

Every procedure also runs as part of a program, so the program form is
not a column of the table. `s` is a session made by `sas_session()`.

## Three ways to run a step

The same PROC MEANS step, first as part of a program:

``` r
res <- sas_run(
  "
data trial;
  input arm $ aval;
  datalines;
A 10.2
A 11.8
B 10.9
B 10.4
;
run;
proc means data=trial n mean maxdec=2;
  class arm;
  var aval;
run;
"
)
```

Then as a step in a session. `data` names a data set of the session:

``` r
s <- sas_session(work = list(trial = res$work$trial))

s |>
  sas_proc_step(
    sas_proc_means(
      data = "trial",
      options = sas_means_options(maxdec = 2),
      stats = c(n, mean),
      class = arm,
      var = aval
    )
  )

cat(sas_ods_listing(s), sep = "\n")
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#>    Analysis Variable : aval
#> 
#>          N
#> arm    Obs    N            Mean
#> -------------------------------
#> A        2    2           11.00
#> 
#> B        2    2           10.65
#> -------------------------------
```

Then on a data frame:

``` r
trial <- res$work$trial

m <- trial |>
  sas_proc_means(
    options = sas_means_options(maxdec = 2),
    stats = c(n, mean),
    class = arm,
    var = aval
  )
```

The three forms build and compute the step the same way, so they give
the same tables.

## Printing a result

Nothing is printed when a result is made. Typing its name at the console
shows everything at once:

  - the log: the counts of ERRORs and WARNINGs and the messages of the
    step;
  - the listing;
  - the data sets the step wrote, one line each;
  - the HTML document in the viewer, when R runs interactively with one
    (RStudio, Positron, VS Code with the R extension).

`options(sasonr.print = )` chooses the parts:

| Value                 | In the console                         | In the viewer |
| --------------------- | -------------------------------------- | ------------- |
| `"all"` (the default) | log, listing, data sets                | HTML document |
| `"html"`              | nothing (the listing without a viewer) | HTML document |
| `"listing"`           | listing                                | nothing       |
| `"both"`              | listing                                | HTML document |

A result of `sas_run()` prints the same way, with its WORK data sets. In
a document such as this page, a result shows its HTML document. Output
that has no HTML view yet, such as PROC UNIVARIATE, prints a note under
the listing instead.

In a plain R session the default gives:

``` r
print(m)
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#>    Analysis Variable : aval
#> 
#>          N
#> arm    Obs    N            Mean
#> -------------------------------
#> A        2    2           11.00
#> 
#> B        2    2           10.65
#> -------------------------------
```

## The parts of a result

Each part of a result can also be taken on its own:

| Function                          | Gives                                                                     |
| --------------------------------- | ------------------------------------------------------------------------- |
| `sas_log(x)`                      | the log; `echo = FALSE` keeps only the messages                           |
| `sas_ods_listing(x)`              | the listing as lines of text, one blank line between pages                |
| `x$listing`                       | the lines of the listing file, with the page breaks of FORMDLIM=          |
| `sas_ods_html(x)`, `x$html`       | the HTML document as one string; `file =` writes it                       |
| `tibble::as_tibble(x)`, `tidy(x)` | the main table as its ODS OUTPUT data set, with the BY variables in front |
| `glance(x)`                       | one row of facts about the step                                           |
| `sas_ods_output(x)`               | the ODS OUTPUT data sets of the step, one per table name                  |
| `x@out$name`                      | an output data set of the step                                            |
| `x$call`                          | the call that made the result                                             |

`tidy()` and `glance()` are the generics of the broom family
(`generics::tidy()`, `generics::glance()`). Each guide says which table
is the main table of its procedure and which output data sets it writes.

``` r
cat(sas_ods_listing(m), sep = "\n")
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#>    Analysis Variable : aval
#> 
#>          N
#> arm    Obs    N            Mean
#> -------------------------------
#> A        2    2           11.00
#> 
#> B        2    2           10.65
#> -------------------------------
generics::glance(m)
#> # A tibble: 1 × 10
#>   procedure obs_read obs_used obs_excluded by_groups status syserr tables
#>   <chr>        <int>    <int>        <int>     <int> <chr>  <chr>   <int>
#> 1 MEANS            4        4            0        NA ok     NA          1
#> # ℹ 2 more variables: output_data_sets <int>, messages <int>
m$call
#> sas_proc_means(data = trial, class = arm, var = aval, options = sas_means_options(maxdec = 2), 
#>     stats = c(n, mean))
```

`sas_ods_listing()` of a result on a data frame has no page numbers; the
TITLE lines of its settings head each page.

The step above has MAXDEC=, an option of the printed output. The ODS
OUTPUT data set of a Summary table with MAXDEC= is not supported yet, so
`as_tibble()` of `m` stops with an “unsupported” error. Without it,
`as_tibble()` gives the Summary table as a data set:

``` r
m2 <- trial |> sas_proc_means(stats = c(n, mean), class = arm, var = aval)
tibble::as_tibble(m2)
#> # A tibble: 2 × 4
#>   arm    NObs aval_N aval_Mean
#>   <chr> <dbl>  <dbl>     <dbl>
#> 1 A         2      2      11  
#> 2 B         2      2      10.6
```

### Output data sets

`res@out` returns an output data set with the label, format and length
of each variable as column attributes:

``` r
mo <- trial |>
  sas_proc_means(
    stats = c(n, mean),
    class = arm,
    var = aval,
    output = sas_means_output(out = "stats", mean = m_aval)
  )
mo@out$stats
#> # A tibble: 3 × 4
#>   arm   `_TYPE_` `_FREQ_` m_aval
#>   <chr>    <dbl>    <dbl>  <dbl>
#> 1 ""           0        4   10.8
#> 2 "A"          1        2   11  
#> 3 "B"          1        2   10.6
```

### ODS tables

`sas_ods_output()` returns the ODS tables as the data sets that the ODS
OUTPUT statement writes:

  - one tibble per table name, as `ODS OUTPUT Summary=s;` writes it;
  - the tables of one name (one per BY group, for example) are merged
    into one data set, with the BY variables in front;
  - the label, format and length of each variable are column attributes,
    as in `res@out`.

<!-- end list -->

``` r
sas_ods_output(m2)
#> $Summary
#> # A tibble: 2 × 4
#>   arm    NObs aval_N aval_Mean
#>   <chr> <dbl>  <dbl>     <dbl>
#> 1 A         2      2      11  
#> 2 B         2      2      10.6
```

`match_all = TRUE` gives one data set per table instead, as `ODS OUTPUT
Summary(MATCH_ALL)=s;` does. The data sets are named `Summary`,
`Summary1`, `Summary2`, and so on. Each carries the ODS path of its
table (`path`) and the values of its BY group (`by`) as attributes:

``` r
by_arm <- trial[order(trial$arm), ] |>
  sas_proc_means(stats = c(mean), by = arm, var = aval)
tabs <- sas_ods_output(by_arm, match_all = TRUE)
names(tabs)
#> [1] "Summary"  "Summary1"
attr(tabs$Summary1, "path")
#> [1] "Means.ByGroup2.Summary"
attr(tabs$Summary1, "by")
#> $arm
#> [1] "B"
```

The data sets are available for the PROC MEANS Summary table and the
PROC TABULATE Table table. With several tables, `match_all = TRUE` needs
PROC MEANS with one BY variable, one analysis variable and the statistic
MEAN alone. For other tables, and for layouts of these tables that
sasonr does not support yet, `sas_ods_output()`, `as_tibble()` and
`tidy()` stop with an “unsupported” error. The listing and
`sas_ods_html()` still show the tables, and `x$tables` holds them as the
listing shows them.

## Attributes and settings

On a data frame:

  - The variables take their label, format and length from the column
    attributes, as `haven::read_sas()` or `res@out` sets them.
  - A column without them gets the defaults: character length the
    longest value, numbers 8, no format.
  - The settings the procedure reads are an argument: `.settings =
    sas_settings(linesize = 100)`, or `.settings = sas_settings(s)` for
    those of a session.

In a session, the step reads the data set from the session, uses the
session’s settings (LINESIZE, user formats, titles) and writes the
listing, the log and the output data sets of the session.

## The HTML document

`sas_ods_html()` writes the procedure output of a result as an HTML
document, with one table per ODS table under the titles. The document
embeds its style sheet, `system.file("css", "sasonr.css", package =
"sasonr")`.

``` r
sas_ods_html(res, file = "means.html")
```

  - `sas_log(res, "html")` gives the log as HTML.
  - The HTML destination is open when a program starts.
  - `ODS HTML CLOSE;` closes it: the tables of the following steps are
    left out of the document.
  - `ODS HTML;` opens it again.
  - Under `OPTIONS NOCENTER;` the tables and titles are on the left;
    otherwise they are centred.

PROC MEANS, PROC FREQ, PROC TABULATE and PROC PRINT have an HTML view.
`sas_ods_html()` stops with an error on output that has none, rather
than leaving it out.

## The RTF document

`ODS RTF FILE="path";` opens the RTF destination. The PROC PRINT and
PROC TABULATE tables of the steps that follow go into the document,
which is written at `ODS RTF CLOSE;`. The document follows the default
RTF style:

  - a heading row repeated on every page;
  - row titles and headings in bold;
  - merged row titles;
  - BY lines;
  - the column widths of that style.

<!-- end list -->

``` r
sas_run(
  "
data trial;
  input arm $ aval;
  datalines;
A 10
B 11
;
run;
ods rtf file=\"trial.rtf\";
proc print data=trial;
run;
ods rtf close;
"
)
```
