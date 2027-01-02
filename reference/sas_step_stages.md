# Internal helpers of the DATA step procedure form

`sas_rt_sum_acc()` is the value of `t = sum(t, x)` after the rows of
`x`, `t` starting missing (a sum in row order, one addition per row).

## Usage

``` r
sas_rt_sum_acc(x)
```

## Arguments

  - x:
    
    A numeric vector.

## Value

The sum.
