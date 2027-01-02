# Validate an array subscript and convert it to a 1-based position

A subscript that is not a whole number is truncated toward zero (sasonr
arrays do so); a missing one or one outside the bounds is an error.

## Usage

``` r
sas_rt_idx(i, lo, dim)
```
