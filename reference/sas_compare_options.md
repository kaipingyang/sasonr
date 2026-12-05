# Options of the PROC COMPARE statement

Builds the `options` argument of `sas_proc_compare()`: one argument per
option of the PROC COMPARE statement that sasonr implements, with the
default of the statement. An option that is not an argument here is not
implemented. A plain list (`options = list(brief = TRUE)`) is accepted
too and checked by the same rules. The data sets (`base`, `compare`,
`out`, `outstats`) are arguments of the procedure, not options.

## Usage

``` r
sas_compare_options(
  noprint = FALSE,
  brief = FALSE,
  nosummary = FALSE,
  listall = FALSE,
  maxprint = NULL,
  method = NULL,
  criterion = NULL,
  outnoequal = FALSE,
  outbase = FALSE,
  outcomp = FALSE,
  outdif = FALSE,
  outall = FALSE,
  outpercent = FALSE
)
```

## Arguments

  - noprint:
    
    No printed output (OUT= and OUTSTATS= are still written).

  - brief:
    
    The short report.

  - nosummary:
    
    No summary reports.

  - listall:
    
    List the variables and observations found in one data set only.

  - maxprint:
    
    The most differences printed, per variable and in total.

  - method:
    
    How two numbers are compared: `"exact"` (the default), `"absolute"`,
    `"relative"` or `"percent"`.

  - criterion:
    
    The criterion of `method` (with a criterion and no method the
    comparison is relative).

  - outnoequal:
    
    Only the observations with a difference in the OUT= data set.

  - outbase, outcomp, outdif, outall, outpercent:
    
    The observations the OUT= data set holds for each pair: the BASE=
    values, the COMPARE= values, the differences (the default), all
    four, the percent differences.

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_compare_options(brief = TRUE, method = "absolute", criterion = 0.01)
#> <sasonr PROC COMPARE options>
#>   brief = TRUE
#>   method = "absolute"
#>   criterion = 0.01
a <- data.frame(id = c(1, 2, 3), x = c(1, 2, 3))
b <- data.frame(id = c(1, 2, 3), x = c(1, 2, 3.001))
res <- a |>
  sas_proc_compare(
    compare = b,
    id = id,
    out = "diffs",
    options = sas_compare_options(noprint = TRUE, outnoequal = TRUE)
  )
sas_out(res, "diffs")
#> # A tibble: 1 × 4
#>   `_TYPE_` `_OBS_`    id        x
#>   <chr>      <dbl> <dbl>    <dbl>
#> 1 DIF            3     3 0.001000
```
