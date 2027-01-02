# The ERROR and WARNING lines of a program in the Markers pane

`sas_markers()` lists the ERROR and WARNING messages of the log of a
result or a session, each with the program file and the line it belongs
to, and shows them in the Markers pane of RStudio. A click on a marker
opens the program at that line, like a click on an ERROR in the log
window of a SAS client.

## Usage

``` r
sas_markers(x)
```

## Arguments

  - x:
    
    A result of `sas_run()` or a session from `sas_session()`.

## Value

A data frame with one row per ERROR or WARNING message, invisibly:
`file` (the program file), `line` and `column` (the place in the
program; `NA` when the message gives none), `type` (`"ERROR"` or
`"WARNING"`) and `message` (the text of the message, its lines joined).

## Details

A program given to `sas_run()` as a string has no file. sasonr writes a
copy of it to the temporary directory of the R session
(`<tempdir>/sasonr/<session>-<n>.sas` for submission `n` of a session)
and the markers point to that copy, so the line numbers are those of the
log. `sas_markers()` writes the copy also in a session that is not
interactive, so that the `file` column names a file that exists. Closing
a session with `sas_session_close()` deletes the copies of its programs;
the copies of a program run without a session stay until R ends.

The lines of a file read with `%INCLUDE` are part of the program in the
log, so a message on such a line points into the temporary copy of the
whole program, not into the included file.

A message written for a step as a whole, without a place of its own (a
data set option that names a variable the step never made, a data set
left incomplete), points to the first line of the step.

A message on a line with a macro reference or call has the line of the
reference, and no column: its column would be one of the text the macro
generated. A message whose place in the program is not known has no line
(`NA`); it is listed, but not shown in the Markers pane and not linked.

In an interactive R session in RStudio the markers are also shown by
themselves at the end of each submission that has ERRORs or WARNINGs,
and cleared after a later submission that has none.
`options(sasonr.markers = FALSE)` turns that off (see
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md));
`sas_markers()` still shows them.

Where the IDE has no Markers pane (Positron, VS Code, a terminal), the
ERROR and WARNING lines of a printed result are links to the program
line instead, when the console shows links
(`cli::ansi_has_hyperlink_support()`). A link opens the program file at
the line. The printed text is the same; only the link is added.
`options(sasonr.hyperlinks = FALSE)` turns the links off; `TRUE` adds
them in RStudio as well.

The markers and links are for display only: the log, the result and the
session are not changed. In a session that is not interactive
(`Rscript`, tests) and while knitr renders a document, `sas_markers()`
returns the table and shows nothing.

## See also

`sas_log()` for the log,
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)
for the options.

## Examples

``` r
res <- sas_run(
  "
data a;
  x = 1 +;
run;
"
)
m <- sas_markers(res)
m[, c("line", "type", "message")]
#>   line    type
#> 1    3   ERROR
#> 2    2 WARNING
#>                                                                                                                                                      message
#> 1 ERROR 22-322: Syntax error, expecting one of the following: a name, a quoted string, a numeric constant, a datetime constant, a missing value, INPUT, PUT.
#> 2                                     WARNING: The data set WORK.A may be incomplete.  When this step was stopped there were 0 observations and 1 variables.
basename(m$file)
#> [1] "program-543783a94ecc.sas" "program-543783a94ecc.sas"
```
