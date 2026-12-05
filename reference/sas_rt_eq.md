# Run-time helpers of earlier versions (now public functions)

Scripts written by earlier sasonr versions call these helpers; each one
forwards to the public function that replaced it: `sas_eq()` and the
other comparisons, `sas_in()`, `sas_between()`, `sas_true()`,
`sas_and()`, `sas_or()`, `sas_not()`, `sas_concat()`, `sas_max_op()`,
`sas_min_op()`, `sas_by_first()`, `sas_by_last()`, `sas_f_lag()` and
`sas_as_char()`.

## Usage

``` r
sas_rt_eq(a, b)

sas_rt_ne(a, b)

sas_rt_lt(a, b)

sas_rt_le(a, b)

sas_rt_gt(a, b)

sas_rt_ge(a, b)

sas_rt_cmp_trunc(op, a, b)

sas_rt_in(x, values)

sas_rt_between(x, lo, hi)

sas_rt_true(x)

sas_rt_not(x)

sas_rt_and(a, b)

sas_rt_or(a, b)

sas_rt_concat(a, b)

sas_rt_max_op(a, b)

sas_rt_min_op(a, b)

sas_rt_first(...)

sas_rt_last(...)

sas_rt_lag_vec(x, n = 1L)

sas_rt_char(x, len)

sas_rt_rtrim(x)
```

## Arguments

  - a, b, x, lo, hi, values, len, n, op, ...:
    
    The arguments of the earlier helper.

## Value

The value of the public function.
