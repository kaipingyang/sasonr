# The log of a session in an editor tab

Writes the log of every submission to a session, in order, to a `.log`
file and opens it in an editor tab of the IDE, with the cursor on its
last line. It is the log window of a SAS client: the text is the log
that printing a result shows in the console, without colours.

## Usage

``` r
sas_log_tab(session)
```

## Arguments

  - session:
    
    A session from `sas_session()`.

## Value

The path of the file, invisibly.

## Details

The tab is off by default, because the console already shows the log.
`options(sasonr.log_tab = TRUE)` (or the environment variable
`SASONR_LOG_TAB=true`) turns it on for every session made with
`sas_session()`: in an interactive R session the file is rewritten and
opened at its last line after each submission. In an IDE that cannot
open a file at a line, that setting stops each submission with an error
before it runs (see
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)).
`sas_log_tab()` opens or refreshes the tab whatever the option says.

The file is `<tempdir>/sasonr/<session id>.log`; it is deleted when the
session is closed. In a session that is not interactive and while knitr
renders a document, `sas_log_tab()` writes the file and does not open
it. The tab only shows the log: the session and its results are not
changed.

RStudio, Positron and VS Code open the file with
`rstudioapi::navigateToFile()`; Positron reuses its tab when the file is
opened again.

## See also

`sas_log()` for the log as a character vector,
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)
for the options.

## Examples

``` r
s <- sas_session()
sas_run(
  "
data a;
  x = 1;
  put x=;
run;
",
  session = s
)
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 1          
#> 2          data a;
#> 3            x = 1;
#> 4            put x=;
#> 5          run;
#> 
#> x=1
#> NOTE: The data set WORK.A has 1 observations and 1 variables.
#> 
#> ── WORK data sets ──
#> 
#> WORK.A: 1 obs, 1 vars
#> 
#> ── Translation ──
#> 
#> DATA step (line 2): L1 vectorised
f <- sas_log_tab(s)
readLines(f)
#> [1] "1          "                                                  
#> [2] "2          data a;"                                           
#> [3] "3            x = 1;"                                          
#> [4] "4            put x=;"                                         
#> [5] "5          run;"                                              
#> [6] ""                                                             
#> [7] "x=1"                                                          
#> [8] "NOTE: The data set WORK.A has 1 observations and 1 variables."
sas_session_close(s)
```
