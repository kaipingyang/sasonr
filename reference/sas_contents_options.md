# Options of the PROC CONTENTS statement

Builds the `options` argument of `sas_proc_contents()`: one argument per
option of the PROC CONTENTS statement that sasonr implements, with the
default of the statement. An option that is not an argument here is not
implemented. A plain list (`options = list(varnum = TRUE)`) is accepted
too and checked by the same rules. The input data set (`data`) and the
output data set (`out`) are arguments of the procedure, not options.

## Usage

``` r
sas_contents_options(
  noprint = FALSE,
  varnum = FALSE,
  short = FALSE,
  position = FALSE,
  details = FALSE,
  nodetails = FALSE,
  nods = FALSE,
  order = NULL,
  memtype = NULL
)
```

## Arguments

  - noprint:
    
    No printed output (the OUT= data set only).

  - varnum:
    
    The variables in creation order instead of alphabetic order.

  - short:
    
    Only the list of variable names.

  - position:
    
    The variables in creation order as well, after the alphabetic list.

  - details, nodetails, nods:
    
    Accepted; they do not change the output for one data set.

  - order:
    
    The order of the variables: alphabetic by default (as `"collate"`),
    `"casecollate"` or `"ignorecase"` (alphabetic ignoring case), or
    `"varnum"` (creation order).

  - memtype:
    
    The member type: only `"data"`.

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_contents_options(varnum = TRUE)
#> <sasonr PROC CONTENTS options>
#>   varnum = TRUE
adsl <- data.frame(usubjid = c("S01", "S02"), age = c(34, 41))
adsl |> sas_proc_contents(options = sas_contents_options(short = TRUE))
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> The CONTENTS Procedure
#> 
#> Alphabetic List of Variables for WORK.ADSL
#> 
#> age usubjid
```
