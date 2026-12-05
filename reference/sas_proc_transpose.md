# PROC TRANSPOSE

The procedure form of PROC TRANSPOSE: one step on a data frame, without
a session. The result is a value (a `sasonr_proc_result`) that holds the
OUT= data set and the messages of the step. PROC TRANSPOSE prints
nothing: its product is the OUT= data set, which `sas_out()` gives.

## Usage

``` r
sas_proc_transpose(
  data,
  ...,
  out = NULL,
  options = NULL,
  .settings = sas_settings()
)
```

## Arguments

  - data:
    
    A data frame (the input data set).

  - ...:
    
    The statements, as arguments named after them.

  - out:
    
    The name of the OUT= data set (a string). Without it the step stops
    with an "unsupported" error: the default DATAn name of the data set
    is not implemented.

  - options:
    
    The options of the PROC statement: `sas_transpose_options()`, or a
    list of them.

  - .settings:
    
    The settings the procedure reads (the user formats of ID values,
    ...): `sas_settings()`.

## Value

A `sasonr_proc_result`: `sas_out()` the OUT= data set (with the label,
format and length of each variable as column attributes), `sas_log()`
the messages (the WARNING of a duplicate ID value with `let = TRUE`),
`res$call` the call. PROC TRANSPOSE writes no ODS table and no listing,
so `as_tibble()` and `sas_tables()` have no table to give; printing the
result shows the log and the OUT= data set.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `data` names a data set of the session (`data = "labs"`, or with
data set options `data = sas_dataset("labs", where = sas_expr("aval
> 0"))`), and the step writes the log and the OUT= data set of the
session. Inside `sas_proc_step()` the call is not run as written: the
step gives it the data set of the session and the settings of the
session.

The options of the PROC statement are one argument, `options`
(`sas_transpose_options()` or a plain list). `data` and `out` are
arguments of their own. Each statement is an argument named after it, in
the order of the step: `var`, `id`, `idlabel`, `copy` and `by` as
variable names (`by = c(subj, visit)`) or as the statement's text (`var
= "x1-x5"`), a WHERE condition built by `sas_expr()`, FORMAT and LABEL
as named vectors (`label = c(aval = "Value")`), and `attrib`. A value
held in a variable is injected with `!!`.

The variables of the data frame take their label, format, informat and
length from the column attributes, as for `sas_proc_means()`.

## Examples

``` r
labs <- data.frame(
  subj = c("S01", "S01", "S02"),
  param = c("ALT", "AST", "ALT"),
  aval = c(25, 22, 31)
)
res <- labs |>
  sas_proc_transpose(
    out = "wide",
    by = subj,
    id = param,
    var = aval
  )
sas_out(res)
#> # A tibble: 2 × 4
#>   subj  `_NAME_`   ALT   AST
#>   <chr> <chr>    <dbl> <dbl>
#> 1 S01   aval        25    22
#> 2 S02   aval        31    NA
```
