# LAG and DIF under a condition, for vectorised code

A LAG or DIF call inside IF runs on the rows where its condition holds;
its queue takes the values of those rows only. The result on such a row
is the value of the `n`-th earlier row where the call ran (or missing);
on the other rows it is `x` itself, which the generated code does not
use.

## Usage

``` r
sas_rt_lag_on(x, n, run, length = NULL)

sas_rt_dif_on(x, n, run)
```

## Arguments

  - x:
    
    The argument values, one per row.

  - n:
    
    The lag.

  - run:
    
    The rows where the call runs (logical, `TRUE` only counts).

  - length:
    
    For character values: their length (the queue starts with blanks of
    this length).
