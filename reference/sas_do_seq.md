# The index values of an iterative DO

The values of the index variable of a `DO index = from TO to BY by`
loop, in order, computed by repeated addition and the end test's
fractional-BY fuzz. The attribute `after` is the value of the index
after the loop: the last value plus `by`, or `from` when the loop runs
zero times. A missing or zero `by` and a missing `from` or `to` stop
with the same runtime errors as the row loop.

## Usage

``` r
sas_do_seq(from, to, by = 1)
```

## Arguments

  - from, to, by:
    
    Numeric scalars: the start, stop and increment.

## Value

A numeric vector (possibly empty) with the attribute `after`.
