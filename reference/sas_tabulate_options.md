# Options of the PROC TABULATE statement

Builds the `options` argument of `sas_proc_tabulate()`: one argument per
option of the PROC TABULATE statement that sasonr implements, with the
default of the statement. An option that is not an argument here is not
implemented. A plain list (`options = list(order = "freq")`) is accepted
too and checked by the same rules. The data set options DATA=,
CLASSDATA= and OUT= are arguments of the procedure (`data`, `classdata`,
`out`), not options. The FORMAT= option and the FORMAT statement do not
clash: the option is `options = sas_tabulate_options(format = "8.2")`,
the statement the `format` argument of the procedure (`format = c(x =
"5.1")`).

## Usage

``` r
sas_tabulate_options(
  missing = FALSE,
  exclusive = FALSE,
  order = NULL,
  format = NULL
)
```

## Arguments

  - missing:
    
    Missing values of the CLASS variables are levels.

  - exclusive:
    
    With `classdata`: only the levels of the CLASSDATA= data set.

  - order:
    
    The order of the class levels: `"internal"` (the default),
    `"formatted"`, `"freq"` or `"data"` (`"unformatted"` is
    `"internal"`).

  - format:
    
    The format of the table cells, as its text (`"8.2"`, `"comma10.1"`).

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_tabulate_options(order = "freq", format = "8.1")
#> <sasonr PROC TABULATE options>
#>   order = "freq"
#>   format = "8.1"
trial <- data.frame(arm = c("A", "B", "A"), age = c(34, 52, 41))
trial |>
  sas_proc_tabulate(
    options = sas_tabulate_options(format = "6.1"),
    class = arm,
    var = age,
    table = sas_tabulate_table("arm all, age*mean")
  )
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 
#> ── Listing ──
#> 
#> The sasonr System
#> 
#> ----------------------------------------
#> |                               | age  |
#> |                               |------|
#> |                               | Mean |
#> |-------------------------------+------|
#> |arm                            |      |
#> |-------------------------------|      |
#> |A                              |  37.5|
#> |-------------------------------+------|
#> |B                              |  52.0|
#> |-------------------------------+------|
#> |All                            |  42.3|
#> ----------------------------------------
```
