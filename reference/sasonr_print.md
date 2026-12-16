# Printing a result

Typing the name of a result at the console prints it: a result of
`sas_run()` or of a procedure function such as `sas_proc_means()`.
Nothing is printed when the result is made, only when it is printed.

## Usage

``` r
# S3 method for class 'sasonr_result'
print(x, ...)

# S3 method for class 'sasonr_proc_result'
print(x, ...)
```

## Arguments

  - x:
    
    A result of `sas_run()` or of a procedure function.

  - ...:
    
    Not used.

## Value

`x`, invisibly.

## Details

By default a result shows everything at once:

  - the log: the counts of ERRORs and WARNINGs and the log lines (for a
    procedure result, the WARNINGs and NOTEs of the computation);

  - the listing;

  - the data sets the step wrote (`WORK data sets` of a program, `Output
    data sets` of a procedure), one line each with the numbers of
    observations and variables;

  - the HTML document in the viewer, when R runs interactively and has a
    viewer (RStudio, Positron, VS Code with the R extension).

A result of `sas_run(session = s)` whose output the results page of the
session shows (`sas_results()`) prints the same console parts, and the
viewer shows the results page at that output.

The parts are also there to take one by one: `x$log` or `sas_log()`,
`x$listing` or `sas_ods_listing()`, and `x$html` or `sas_ods_html()`
(the HTML document is built when it is asked for).

`options(sasonr.print = )` chooses the parts:

  - `"all"` (the default, also when the option is not set): the log, the
    listing and the data sets in the console, and the HTML document in
    the viewer.

  - `"html"`: the HTML document in the viewer only; the listing when
    there is no viewer.

  - `"listing"`: the listing only.

  - `"both"`: the listing in the console and the HTML document in the
    viewer.

The HTML document is never shown in a session that is not interactive
(`Rscript`, knitr, tests). Output that has no HTML view yet (PROC
COMPARE, for example) prints a one-line note under the listing instead;
`sas_ods_html()` fails on it. In a knitr document a procedure result
shows its HTML document, or its listing with `"listing"`.

## Examples

``` r
res <- sas_run("data a;\n  x = 1;\nrun;\nproc means data=a n mean;\n  var x;\nrun;")
res
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 1          data a;
#> 2            x = 1;
#> 3          run;
#> 
#> NOTE: The data set WORK.A has 1 observations and 1 variables.
#> 4          proc means data=a n mean;
#> 5            var x;
#> 6          run;
#> 
#> NOTE: There were 1 observations read from the data set WORK.A.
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
#> 1       1.0000000
#> -----------------
#> 
#> ── WORK data sets ──
#> 
#> WORK.A: 1 obs, 1 vars
#> 
#> ── Translation ──
#> 
#> DATA step (line 1): L1 vectorised
#> PROC MEANS (line 4)
adlb <- data.frame(arm = c("A", "A", "B"), aval = c(10.2, 11.8, 10.9))
m <- adlb |> sas_proc_means(stats = c(n, mean), class = arm, var = aval)
m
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
#> A        2    2      11.0000000
#> 
#> B        1    1      10.9000000
#> -------------------------------
old <- options(sasonr.print = "listing")
m
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#>    Analysis Variable : aval
#> 
#>          N
#> arm    Obs    N            Mean
#> -------------------------------
#> A        2    2      11.0000000
#> 
#> B        1    1      10.9000000
#> -------------------------------
options(old)
```
