# Settings of a procedure

The session context a procedure reads, as one value: LINESIZE, PAGESIZE,
CENTER, the user format catalog, the pending ODS OUTPUT requests, ODS
TRACE and the TITLE lines. `sas_settings()` builds one from its
arguments (the SAS defaults for the others); `sas_settings(s)` takes the
snapshot of the session `s`. A settings object never changes once made:
the format catalog it holds is a copy, so later statements in the
session do not reach it.

## Usage

``` r
sas_settings(
  session = NULL,
  linesize = 132L,
  pagesize = Inf,
  center = settings_default_center(),
  formdlim = settings_default_formdlim(),
  formats = list(),
  ods_output = list(),
  ods_trace = FALSE,
  titles = settings_default_titles(),
  footnotes = character()
)
```

## Arguments

  - session:
    
    A session from `sas_session()` to take the snapshot of; then no
    other argument may be given.

  - linesize:
    
    LINESIZE: one whole number from 64 to 256 (default 132).

  - pagesize:
    
    PAGESIZE: `Inf` (no page breaks, the default) or one whole number of
    at least 15. A finite PAGESIZE also breaks the log into pages, each
    starting with the page header line `The sasonr System` after a form
    feed and a blank line (under NODATE NONUMBER). The first log page
    counts `options(sasonr.log_start_lines)` lines before the program
    (default 0): the start-up lines of a batch log. In a session the
    line count runs on over its submissions: a page that one submission
    begins is filled by the next.

  - center:
    
    CENTER (`TRUE`) or NOCENTER (`FALSE`). The default is the CENTER
    setting of a new session (`options(sasonr.center)`).

  - formdlim:
    
    FORMDLIM: `""` (a form feed starts each page after the first, the
    default) or one character, written over the line between two lines
    holding one blank at the start of each page. The default is the
    FORMDLIM= setting of a new session (`options(sasonr.formdlim)`).

  - formats:
    
    The user format catalog: a catalog from `sas_proc_format()` (several
    combined with `c()`), or a named list of format definitions, keyed
    `"value:name"`, `"value:$name"` or `"invalue:name"`. The snapshot of
    a session that ran PROC FORMAT, `sas_settings(s)`, holds the
    session's catalog.

  - ods\_output:
    
    The pending ODS OUTPUT requests (a list), as a session holds them
    after an ODS OUTPUT statement.

  - ods\_trace:
    
    ODS TRACE ON (`TRUE`) or OFF (`FALSE`, the default).

  - titles:
    
    The TITLE lines (a character vector, TITLE1 first) that head the
    printed output. The default is the TITLE line of a new session:
    `"The sasonr System"`, sasonr's counterpart of the default title of
    SAS. The R option `sasonr.default_title` gives another one; `""` or
    `character()` means no title, as after a `TITLE;` statement.

  - footnotes:
    
    The FOOTNOTE lines (a character vector, FOOTNOTE1 first) at the
    bottom of each page. The default is none. Procedures that break
    their output into pages (PROC REPORT) count them.

## Value

A `sasonr_settings` object (a list with the fields `linesize`,
`pagesize`, `center`, `formdlim`, `formats`, `ods_output`, `ods_trace`,
`titles` and `footnotes`). Printing it shows a short summary.

## Details

A procedure form such as `sas_proc_means()` on a data frame reads its
settings from its `.settings` argument (by default `sas_settings()`, the
SAS defaults). Run as a step in a session (`sas_proc_step()` or
`sas_run()`), a procedure is given the snapshot of that session instead:
its options, formats and TITLE lines.

## See also

`sas_proc_means()`, `sas_proc_step()`.

## Examples

``` r
sas_settings(linesize = 100)
#> <sasonr settings>
#>   linesize: 100  pagesize: Inf  center: FALSE
#>   user formats: 0  ODS OUTPUT requests: 0  ODS TRACE: FALSE
#>   titles: 1
# TITLE lines head the listing of the procedure
adlb <- data.frame(arm = c("A", "A", "B", "B"), aval = c(10.2, 11.8, 10.9, 10.4))
titles <- c("Table 14.1", "Safety population")
res <- adlb |>
  sas_proc_means(
    stats = c(n, mean),
    class = arm,
    var = aval,
    .settings = sas_settings(titles = titles)
  )
sas_ods_listing(res)
#>  [1] "Table 14.1"                      "Safety population"              
#>  [3] ""                                "The MEANS Procedure"            
#>  [5] ""                                "   Analysis Variable : aval"    
#>  [7] ""                                "         N"                     
#>  [9] "arm    Obs    N            Mean" "-------------------------------"
#> [11] "A        2    2      11.0000000" ""                               
#> [13] "B        2    2      10.6500000" "-------------------------------"
# the snapshot of a session: its options and TITLE lines
s <- sas_session()
invisible(sas_run("options linesize=80; title 'Lab values';", session = s))
sas_settings(s)
#> <sasonr settings>
#>   linesize: 80  pagesize: Inf  center: FALSE
#>   user formats: 0  ODS OUTPUT requests: 0  ODS TRACE: FALSE
#>   titles: 1
sas_session_close(s)
```
