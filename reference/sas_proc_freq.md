# PROC FREQ

The procedure form of PROC FREQ: one step on a data frame, without a
session. The result is a value (a `sasonr_proc_result`) that holds the
ODS tables, the OUT= data sets, the listing and the messages of the
step; nothing is printed until the result is printed.

## Usage

``` r
sas_proc_freq(data, ..., options = NULL, .settings = sas_settings())
```

## Arguments

  - data:
    
    A data frame (the input data set).

  - ...:
    
    The statements, as arguments named after them.

  - options:
    
    The options of the PROC statement: `sas_freq_options()`, or a list
    of them.

  - .settings:
    
    The settings the procedure reads (LINESIZE, CENTER, the user
    formats, the TITLE lines that head the listing, ...):
    `sas_settings()`.

## Value

A `sasonr_proc_result`, with the parts and the printing of the result of
`sas_proc_means()`: `res@out` gives an OUT= data set or the data set of
the OUTPUT statement, `sas_ods_listing()` the listing and
`sas_ods_html()` the HTML view. The ODS OUTPUT data sets of the PROC
FREQ tables are not available yet: `sas_ods_output()`, `as_tibble()` and
`tidy()` stop with an "unsupported" error; `res$tables` holds the tables
as the listing shows them. Some PROC FREQ output is in the listing but
not yet an ODS table; for such a result `sas_ods_html()` fails rather
than leave it out, and printing shows the listing.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `data` names a data set of the session (`data = "ae"`, or with
data set options `data = sas_dataset("ae", where = sas_expr("aeser =
'Y'"))`), and the step writes the log, the listing and the output data
sets of the session. Inside `sas_proc_step()` the call is not run as
written: the step gives it the data set of the session and the settings
of the session.

The options of the PROC statement are one argument, `options`
(`sas_freq_options()` or a plain list); `data` is an argument of its
own. Each statement is an argument named after it, in the order of the
step (a statement given twice is two arguments): `tables` built by
`sas_freq_tables()` (`tables = sas_freq_tables("arm*sev / chisq")`),
`by` as variable names (`by = c(arm, desc(week))`), `where` built by
`sas_expr()`, `weight` as a variable name or the statement's text
(`weight = "count / zeros"`), `exact` built by `sas_freq_exact()`,
`output` as the statement's text (`output = "out=stats chisq"`), FORMAT
and LABEL as named vectors (`format = c(sev = "$sevf.")`), and `attrib`.
A value held in a variable is injected with `!!`.

The variables of the data frame take their label, format, informat and
length from the column attributes, as for `sas_proc_means()`.

## Examples

``` r
ae <- data.frame(
  arm = c("A", "A", "B", "B", "B"),
  sev = c("MILD", "SEVERE", "MILD", "MILD", "SEVERE")
)
res <- ae |> sas_proc_freq(tables = sas_freq_tables("sev"))
res
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> The FREQ Procedure
#> 
#>                                    Cumulative    Cumulative
#> sev       Frequency     Percent     Frequency      Percent
#> -----------------------------------------------------------
#> MILD             3       60.00             3        60.00
#> SEVERE           2       40.00             5       100.00
# the counts of a two-way table as an OUT= data set, without printed output
res <- ae |>
  sas_proc_freq(
    options = sas_freq_options(noprint = TRUE),
    tables = sas_freq_tables("arm*sev / out=counts")
  )
res@out$counts
#> # A tibble: 4 × 4
#>   arm   sev    COUNT PERCENT
#>   <chr> <chr>  <dbl>   <dbl>
#> 1 A     MILD       1      20
#> 2 A     SEVERE     1      20
#> 3 B     MILD       2      40
#> 4 B     SEVERE     1      20
```
