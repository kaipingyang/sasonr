# Options of the PROC UNIVARIATE statement

Builds the `options` argument of `sas_proc_univariate()`: one argument
per option of the PROC statement that sasonr implements, with the
default of the statement. An option that is not an argument here is not
implemented. A plain list (`options = list(noprint = TRUE)`) is accepted
too and checked by the same rules. The input data set (`data`) is an
argument of the procedure, not an option.

## Usage

``` r
sas_univariate_options(noprint = FALSE, pctldef = NULL, vardef = NULL)
```

## Arguments

  - noprint:
    
    No printed output (the OUTPUT data sets only).

  - pctldef:
    
    The definition of the percentiles (1 to 5; 5 by default).

  - vardef:
    
    The divisor of the variance: `"df"` (the default), `"n"`, `"wdf"` or
    `"weight"` (`"wgt"`).

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_univariate_options(noprint = TRUE, pctldef = 4)
#> <sasonr PROC UNIVARIATE options>
#>   noprint = TRUE
#>   pctldef = 4
df <- data.frame(x = c(1, 2, 4, 8))
res <- df |>
  sas_proc_univariate(
    options = sas_univariate_options(noprint = TRUE),
    var = x,
    output = sas_stats_output(out = "q", median = md, q3 = up)
  )
sas_out(res, "q")
#> # A tibble: 1 × 2
#>      up    md
#>   <dbl> <dbl>
#> 1     6     3
```
