# DO loop test for an iterative DO

The index passes the stop value only when it is past it by more than a
small fraction of |BY|: an index that a fractional BY carried just
beyond the stop value by rounding (`do f = 0 to 0.3 by 0.1;`:
0.30000000000000004) still runs the body. The fraction lies between
1.05e-8 and 1.055e-8; an index inside that band fails loud.

## Usage

``` r
sas_rt_do_test(i, to, by)
```
