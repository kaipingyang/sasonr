# Options of the PROC TRANSPOSE statement

Builds the `options` argument of `sas_proc_transpose()`: one argument
per option of the PROC TRANSPOSE statement that sasonr implements, with
the default of the statement. An option that is not an argument here is
not implemented. A plain list (`options = list(prefix = "v_")`) is
accepted too and checked by the same rules. The data sets (`data`,
`out`) are arguments of the procedure, not options.

## Usage

``` r
sas_transpose_options(
  prefix = NULL,
  suffix = NULL,
  delimiter = NULL,
  name = NULL,
  label = NULL,
  let = FALSE,
  noprint = FALSE
)
```

## Arguments

  - prefix:
    
    The start of the names of the new variables (`COL` without an ID
    statement).

  - suffix:
    
    The end of the names of the new variables.

  - delimiter:
    
    The text between the values of several ID variables in a new
    variable name (DELIMITER=, also written DELIM=).

  - name:
    
    The name of the variable that holds the names of the transposed
    variables (`_NAME_` by default).

  - label:
    
    The name of the variable that holds their labels (`_LABEL_` by
    default).

  - let:
    
    A duplicate ID value in a BY group is a WARNING and the last
    observation of the duplicates wins (without it, an ERROR).

  - noprint:
    
    Accepted; PROC TRANSPOSE prints nothing.

## Value

A `sasonr_proc_options` object: the options given, in the order given
(switches that are `FALSE` and values that are `NULL` left out).

## Examples

``` r
sas_transpose_options(prefix = "v_", name = "param")
#> <sasonr PROC TRANSPOSE options>
#>   prefix = "v_"
#>   name = "param"
labs <- data.frame(subj = c("S01", "S01", "S02"), aval = c(25, 22, 31))
res <- labs |>
  sas_proc_transpose(
    out = "wide",
    options = sas_transpose_options(prefix = "v_"),
    by = subj,
    var = aval
  )
sas_out(res)
#> # A tibble: 2 × 4
#>   subj  `_NAME_`   v_1   v_2
#>   <chr> <chr>    <dbl> <dbl>
#> 1 S01   aval        25    22
#> 2 S02   aval        31    NA
```
