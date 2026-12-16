# PROC PRINT

The procedure form of PROC PRINT: one step on a data frame, without a
session. The result is a value (a `sasonr_proc_result`) that holds the
printed table (the ODS table Print, one per BY group), the listing and
the messages of the step; nothing is printed until the result is
printed.

## Usage

``` r
sas_proc_print(data, ..., options = NULL, .settings = sas_settings())
```

## Arguments

  - data:
    
    A data frame (the input data set).

  - ...:
    
    The statements, as arguments named after them.

  - options:
    
    The options of the PROC statement: `sas_print_options()`, or a list
    of them.

  - .settings:
    
    The settings the procedure reads (LINESIZE, the user formats, the
    TITLE lines that head the listing, ...): `sas_settings()`.

## Value

A `sasonr_proc_result`, printed as the result of `sas_proc_means()`:
`sas_ods_listing()` gives the listing and `sas_ods_html()` the HTML
tables. PROC PRINT has no output tables, so `sas_ods_output()`,
`as_tibble()` and `tidy()` of the result stop with an "unsupported"
error.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `data` names a data set of the session (`data = "adsl"`, or with
data set options `data = sas_dataset("adsl", obs = 10)`), and the step
writes the log and the listing of the session. Inside `sas_proc_step()`
the call is not run as written: the step gives it the data set of the
session and the settings of the session.

The options of the PROC statement are one argument, `options`
(`sas_print_options()` or a plain list); `data` is an argument of its
own. Each statement is an argument named after it, in the order of the
step:

|                |                                            |
| -------------- | ------------------------------------------ |
| SAS statement  | argument                                   |
| `VAR`          | `var = c(usubjid, age)` or `var = "x1-x5"` |
| `ID`           | `id = usubjid`                             |
| `BY`           | `by = c(arm, visit)`                       |
| `SUM`, `SUMBY` | `sum = c(dose, n)`, `sumby = arm`          |
| `WHERE`        | `where = sas_expr("age > 30")`             |
| `FORMAT`       | `format = c(dose = "8.2")`                 |

A value held in a variable is injected with `!!`.

The variables of the data frame take their label, format, informat and
length from the column attributes, as for `sas_proc_means()`. The Obs
column numbers the rows of the data frame (before `where`).

## Examples

``` r
adsl <- data.frame(
  arm = c("A", "A", "B"),
  usubjid = c("S01", "S02", "S03"),
  dose = c(10, 7.5, 20)
)
res <- adsl |> sas_proc_print(var = c(usubjid, dose))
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
#> Obs    usubjid    dose
#> 
#>  1       S01      10.0
#>  2       S02       7.5
#>  3       S03      20.0
# one table per BY group, with the sums
adsl |> sas_proc_print(by = arm, var = c(usubjid, dose), sum = dose)
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> arm=A
#> 
#> Obs    usubjid    dose
#> 
#>   1      S01      10.0
#>   2      S02       7.5
#> ---               ----
#> arm               17.5
#> 
#> 
#> arm=B
#> 
#> Obs    usubjid    dose
#> 
#>   3      S03      20.0
#>                   ====
#>                   37.5
```
