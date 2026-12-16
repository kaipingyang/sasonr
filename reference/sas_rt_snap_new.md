# The rows written by the OUTPUT statements of a vectorised step

`sas_rt_snap_new(vars)` holds them; `df |> sas_rt_snap(snap, guard, to)`
(one per OUTPUT statement, where it stands in the pipeline) keeps the
output columns `vars` and the row number `.r` of the rows where the
guard column is TRUE (all rows without one) and returns `df` unchanged;
`sas_rt_snap_rows(snap, k)` gives the rows written to the `k`-th output
data set in the order the step writes them: by row, and within a row in
statement order.

## Usage

``` r
sas_rt_snap_new(vars = character())

sas_rt_snap(df, snap, guard = NULL, to = NULL)

sas_rt_snap_rows(snap, k = 1L)
```

## Arguments

  - vars:
    
    The output columns (of all output data sets).

  - df:
    
    The data of the step at the OUTPUT statement.

  - snap:
    
    The result of `sas_rt_snap_new()`.

  - guard:
    
    NULL or the name of the logical guard column.

  - to:
    
    NULL (an OUTPUT statement without data set names: every output data
    set) or the positions of the output data sets it names.

  - k:
    
    The position of the output data set on the DATA statement.
