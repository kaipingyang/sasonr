# A RETAIN variable carried forward over the rows

`sas_retain(values, .when, .init)` is a variable named on a RETAIN
statement (or a variable kept by a sum statement) whose assignments run
under conditions. On each row the variable takes the value of the last
assignment that runs on that row; on a row where none runs it keeps the
value of the row before (the first rows: `.init`, the initial value of
RETAIN).

## Usage

``` r
sas_retain(values, .when, .init = NA_real_)
```

## Arguments

  - values:
    
    The values of the assignments in program order: one vector, or a
    list of vectors (each as long as the data or of length 1).

  - .when:
    
    The rows where each assignment runs: a logical vector, or a list of
    them parallel to `values` (only `TRUE` counts).

  - .init:
    
    The initial value: `NA` (numeric missing) by default, a string for a
    character variable.

## Value

A vector as long as `.when`.

## See also

Other SAS operators and values: `sas_add()`, `sas_as_char()`,
`sas_concat()`, `sas_cumsum()`, `sas_eq()`, `sas_first()`,
`sas_fn_lag()`, `sas_if_else()`, `sas_in()`, `sas_true()`

## Examples

``` r
# retain last; if x > 0 then last = x;
x <- c(3, -1, 5, -2)
sas_retain(x, .when = x > 0)
#> [1] 3 3 5 5
# 3 3 5 5
# two assignments: the later one wins on rows where both apply
sas_retain(list(1, 2), .when = list(c(TRUE, FALSE, TRUE), c(FALSE, FALSE, TRUE)))
#> [1] 1 1 2
# 1 1 2
```
