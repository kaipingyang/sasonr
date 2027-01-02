# PUT lines kept where the statement stands (L2)

A PUT statement before other statements of a vectorised step: the
pipeline computes its line in column `col` and `sas_rt_put_keep()` keeps
the lines of the rows where it runs (`guard`), with their row number
`.r`, then drops the column. `sas_rt_put_flush()` returns every kept
line in row order, the lines of one row in statement order.

## Usage

``` r
sas_rt_put_new()

sas_rt_put_keep(df, puts, col, guard = NULL)

sas_rt_put_flush(puts)
```

## Arguments

  - df:
    
    The data of the step at the PUT statement.

  - puts:
    
    The result of `sas_rt_put_new()`.

  - col:
    
    The name of the line column.

  - guard:
    
    NULL or the name of the logical guard column.
