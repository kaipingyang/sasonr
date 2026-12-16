# PROC COMPARE

The procedure form of PROC COMPARE: one step on two data frames, without
a session. The result is a value (a `sasonr_proc_result`) that holds the
ODS tables, the OUT= and OUTSTATS= data sets, the listing, the messages
and the SYSINFO return code of the step; nothing is printed until the
result is printed.

## Usage

``` r
sas_proc_compare(
  base,
  compare = NULL,
  ...,
  out = NULL,
  outstats = NULL,
  options = NULL,
  .settings = sas_settings()
)
```

## Arguments

  - base:
    
    A data frame (the BASE= data set).

  - compare:
    
    A data frame (the COMPARE= data set).

  - ...:
    
    The statements, as arguments named after them.

  - out, outstats:
    
    The OUT= and OUTSTATS= data sets (names).

  - options:
    
    The options of the PROC statement: `sas_compare_options()`, or a
    list of them.

  - .settings:
    
    The settings the procedure reads (LINESIZE, the user formats, the
    TITLE lines that head the listing, ...): `sas_settings()`.

## Value

A `sasonr_proc_result`, with the parts and the printing of the result of
`sas_proc_means()`: `sas_ods_listing()` the report, `res@out` the OUT=
and OUTSTATS= data sets, `res$macro$sysinfo$value` the SYSINFO return
code (`"0"` when the data sets are equal). The ODS tables of PROC
COMPARE have no HTML view yet: `sas_ods_html()` fails, and printing
shows the listing.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `base` and `compare` name data sets of the session (`base =
"adsl"`, or with data set options `base = sas_dataset("adsl", where =
sas_expr("age > 60"))`), and the step writes the log, the listing, the
output data sets and the macro variable SYSINFO of the session. Inside
`sas_proc_step()` the call is not run as written: the step gives it the
data sets of the session and the settings of the session.

The options of the PROC statement are one argument, `options`
(`sas_compare_options()` or a plain list). `base`, `compare`, `out` and
`outstats` are arguments of their own. Each statement is an argument
named after it, in the order of the step: `id`, `by`, `var` and `with`
as variable names (`id = c(usubjid, visitnum)`) or as the statement's
text (`var = "x1-x5"`). A value held in a variable is injected with
`!!`.

The data frames are compared as two data sets named after the variables
they were given as (`a |> sas_proc_compare(compare = b)` compares WORK.A
with WORK.B); their variables take their label, format, informat and
length from the column attributes, as for `sas_proc_means()`. Both data
sets must be given: without `compare` the call fails.

## Examples

``` r
a <- data.frame(id = c(1, 2, 3), x = c(1, 2, 3))
b <- data.frame(id = c(1, 2, 3), x = c(1, 2, 9))
res <- a |> sas_proc_compare(compare = b, id = id)
cat(sas_ods_listing(res)[1:12], sep = "\n")
#> The sasonr System
#> 
#> The COMPARE Procedure
#> Comparison of WORK.A with WORK.B
#> (Method=EXACT)
#> 
#> Data Set Summary
#> 
#> Dataset           Created          Modified  NVar    NObs
#> 
#> WORK.A   16DEC26:20:22:17  16DEC26:20:22:17     2       3
#> WORK.B   16DEC26:20:22:17  16DEC26:20:22:17     2       3
res$macro$sysinfo$value
#> [1] "4096"
```
