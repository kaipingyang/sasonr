# Options of the PROC FREQ statement

Builds the `options` argument of `sas_proc_freq()`: one argument per
option of the PROC FREQ statement that sasonr implements, with the
default of the statement. An option that is not an argument here is not
implemented. A plain list (`options = list(order = "freq")`) is accepted
too and checked by the same rules. The input data set (`data`) is an
argument of the procedure, not an option.

## Usage

``` r
sas_freq_options(
  noprint = FALSE,
  nlevels = FALSE,
  order = NULL,
  page = FALSE,
  compress = FALSE
)
```

## Arguments

  - noprint:
    
    No printed output (the OUT= data sets and the data set of the OUTPUT
    statement are still written).

  - nlevels:
    
    The table of the number of levels of each variable.

  - order:
    
    The order of the levels: `"internal"` (the default), `"formatted"`,
    `"freq"` or `"data"` (`"unformatted"` is `"internal"`).

  - page, compress:
    
    Accepted only with `noprint = TRUE`: the page layout they ask for is
    not implemented, so with printed output they fail loud.

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_freq_options(order = "freq", nlevels = TRUE)
#> <sasonr PROC FREQ options>
#>   order = "freq"
#>   nlevels = TRUE
ae <- data.frame(sev = c("MILD", "SEVERE", "MILD"))
ae |> sas_proc_freq(options = sas_freq_options(order = "freq"), tables = sas_freq_tables("sev"))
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
#> MILD             2       66.67             2        66.67
#> SEVERE           1       33.33             3       100.00
```
