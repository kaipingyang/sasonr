# The SAS source of a step

Provenance of a step verb in a script: the program lines it came from
and its text, written as the source echo of the log. A verb called
without it runs the same computation; the log then echoes a SAS form of
the call.

## Usage

``` r
sas_src(lines, text, col = 1L, places = NULL, end = FALSE, macro = FALSE)
```

## Arguments

  - lines:
    
    Integer program line numbers of the step.

  - text:
    
    The SAS text of the step (after macro resolution).

  - col:
    
    The column of the first character of `text` in its program line (a
    step that starts after other text on that line): the columns of the
    NOTE places on that line count from there.

  - places:
    
    The program columns of the text on lines with macro references, for
    the NOTE places there: groups of four whole numbers (line, first and
    last column in `text`, the number added to give the program column);
    `(line, 0, 0, n)` says that the line and the `n` lines after it have
    no column that is program text. A NOTE place on such a line outside
    these runs stops with an "unsupported" error.

  - end:
    
    `TRUE` when the program ends with this text: a PROC SQL step without
    QUIT ends here (its NOTE on the pages it printed).

  - macro:
    
    `TRUE` when `text` is the program text with macro code that the
    macro processor resolves when the step runs: references to macro
    variables whose values are known only then (set by `SELECT ... INTO
    :` in an earlier step), or calls of macros the program defines. The
    step's attributes and log come from the resolved text.

## Value

A `sas_src` object.

## Examples

``` r
sas_src(8:10, "proc sort data=adsl out=bysubj;\n  by descending age;\nrun;")
#> <sas_src> lines 8-10
#> proc sort data=adsl out=bysubj;
#>   by descending age;
#> run;
sas_src(4L, "data a; a = .; x = 1 + a; run;", col = 21L)
#> <sas_src> lines 4-4
#> data a; a = .; x = 1 + a; run;
```
