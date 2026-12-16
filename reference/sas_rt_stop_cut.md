# The rows a vectorised step processes before a STOP statement

`df |> sas_rt_stop_cut(guard)` stands where the STOP statement stands in
the pipeline (right after the reading, see `stop_cut_at()`): the first
row where the guard column is TRUE (the first row without one) is the
row that executes STOP. The step read the rows up to and including it
(the observation counts of the read NOTEs), but that row and the rows
after it run no further statement and are not written. Without such a
row `df` is returned unchanged.

## Usage

``` r
sas_rt_stop_cut(df, guard = NULL)
```

## Arguments

  - df:
    
    The data of the step at the STOP statement.

  - guard:
    
    NULL or the name of the logical guard column.
