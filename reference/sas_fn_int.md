# SAS `INT(argument)`

Integer part, with fuzz. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value. A missing value (`.` or a special missing value such
    as `.A`) gives a missing result. Fuzzed: a value within about 1E-12
    of an integer is treated as that integer.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

A value within 1.5e-12 of the next integer counts as that integer;
`INT(0)` is -0.

## See also

Other numeric functions: `sas_fn_abs()`, `sas_fn_arcos()`,
`sas_fn_arsin()`, `sas_fn_atan()`, `sas_fn_atan2()`, `sas_fn_beta()`,
`sas_fn_ceil()`, `sas_fn_ceilz()`, `sas_fn_choosen()`,
`sas_fn_coalesce()`, `sas_fn_comb()`, `sas_fn_constant()`,
`sas_fn_cos()`, `sas_fn_cosh()`, `sas_fn_divide()`, `sas_fn_exp()`,
`sas_fn_fact()`, `sas_fn_floor()`, `sas_fn_floorz()`, `sas_fn_gamma()`,
`sas_fn_gcd()`, `sas_fn_ifn()`, `sas_fn_intz()`, `sas_fn_lcm()`,
`sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# INT: each call is explained above it and followed by its result

# INT returns the integer part, dropping the fraction: 2.
sas_fn_int(2.7) # int(2.7) = 2
#> [1] 2

# INT truncates towards zero, so -2.7 gives -2.
sas_fn_int(-2.7) # int(-2.7) = -2
#> [1] -2

# INT is fuzzed: a value within about 1E-12 of an integer gives that integer,
# 3.
sas_fn_int(3 - 1e-13) # int(3 - 1e-13) = 3
#> [1] 3

# A missing argument gives a missing result.
sas_fn_int(NA_real_) # int(.) = .
#> [1] NA
```
