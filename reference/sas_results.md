# The results page of a session

One HTML page that shows the procedure output of every submission to a
session, newest at the bottom, with a contents panel on the left: each
submission, its procedure steps and their tables, each a link to its
place on the page. It is the page a SAS client shows in its results
window.

## Usage

``` r
sas_results(session)
```

## Arguments

  - session:
    
    A session from `sas_session()`.

## Value

The path of the page, invisibly.

## Details

In an interactive R session in an IDE with a viewer (RStudio, Positron,
VS Code with the R extension) the page opens in the viewer by itself and
is refreshed after each submission that writes procedure output, for
every session made with `sas_session()`. `options(sasonr.results_page =
FALSE)` turns that off (see
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md));
`sas_results()` still opens the page. `options(sasonr.results_page =
TRUE)` in an R session without a viewer stops each submission with an
error before it runs. `options(sasonr.ide = FALSE)` turns off every IDE
feature: the session keeps no output for the page, and `sas_results()`
does not open it. Without `session`, `sas_run()` has no results page:
printing its result shows its output in the viewer.

A session keeps its procedure output for the page in an interactive R
session and while knitr renders a document. In a session that is not
interactive (`Rscript`, tests) it keeps none, and the page has no
output.

The page is written to a file in the temporary directory of the R
session. Outside an IDE, in a session that is not interactive and while
knitr renders a document, `sas_results()` writes the file and does not
open it. The page only shows the output: the session and its results are
not changed.

Output that has no HTML view yet (PROC COMPARE, for example) gets a
one-line note on the page; `sas_ods_listing()` gives its listing.

## See also

`sas_ods_html()` for the HTML document of one result,
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)
for the options.

## Examples

``` r
s <- sas_session()
sas_run(
  "
data a;
  input grp $ x;
  datalines;
a 1
b 4
;
run;
proc means data=a n mean;
  var x;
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
#> 3            input grp $ x;
#> 4            datalines;
#> 
#> NOTE: The data set WORK.A has 2 observations and 2 variables.
#> 7          ;
#> 8          run;
#> 9          proc means data=a n mean;
#> 10           var x;
#> 11         run;
#> 
#> NOTE: There were 2 observations read from the data set WORK.A.
#> NOTE: The PROCEDURE MEANS printed page 1.
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#> Analysis Variable : x
#> 
#> N            Mean
#> -----------------
#> 2       2.5000000
#> -----------------
#> 
#> ── WORK data sets ──
#> 
#> WORK.A: 2 obs, 2 vars
#> 
#> ── Translation ──
#> 
#> DATA step (line 2): L1 vectorised
#> PROC MEANS (line 9)
page <- sas_results(s)
basename(page)
#> [1] "results.html"
sas_session_close(s)
```
