# Options of the PROC PRINT statement

Builds the `options` argument of `sas_proc_print()`: one argument per
option of the PROC PRINT statement that sasonr implements, with the
default of the statement. An option that is not an argument here is not
implemented (WIDTH=, DOUBLE, HEADING= and the others fail). A plain list
(`options = list(noobs = TRUE)`) is accepted too and checked by the same
rules. The input data set (`data`) is an argument of the procedure, not
an option.

## Usage

``` r
sas_print_options(
  noobs = FALSE,
  label = FALSE,
  split = NULL,
  obs = NULL,
  n = FALSE,
  uniform = FALSE,
  contents = NULL
)
```

## Arguments

  - noobs:
    
    No Obs column.

  - label:
    
    The variable labels as column headings (the names without them).

  - split:
    
    The character that splits a label into heading lines (SPLIT=); it
    implies `label = TRUE`.

  - obs:
    
    The heading of the Obs column (OBS=; `"Obs"` by default).

  - n:
    
    The number of observations under the table (of each BY group).

  - uniform:
    
    The same column widths on every page (not with a BY statement).

  - contents:
    
    The text of the table in a table of contents (CONTENTS=); it does
    not change the listing or the HTML table.

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_print_options(noobs = TRUE, split = "*")
#> <sasonr PROC PRINT options>
#>   noobs = TRUE
#>   split = "*"
adsl <- data.frame(usubjid = c("S01", "S02"), age = c(34, 51))
adsl |> sas_proc_print(options = sas_print_options(noobs = TRUE))
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> usubjid    age
#> 
#>   S01       34
#>   S02       51
```
