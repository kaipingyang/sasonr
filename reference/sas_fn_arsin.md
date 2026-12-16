# SAS `ARSIN(argument)`

Arcsine. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value in from -1 to 1. Values outside the domain give a
    missing result with a note in the log; missing gives missing.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Missing arguments (including special missing values) give an ordinary
missing value and are reported in the log; R propagates NA/NaN silently
and has no special missing values.

## See also

Other numeric functions: `sas_fn_abs()`, `sas_fn_arcos()`,
`sas_fn_atan()`, `sas_fn_atan2()`, `sas_fn_beta()`, `sas_fn_ceil()`,
`sas_fn_ceilz()`, `sas_fn_choosen()`, `sas_fn_coalesce()`,
`sas_fn_comb()`, `sas_fn_constant()`, `sas_fn_cos()`, `sas_fn_cosh()`,
`sas_fn_divide()`, `sas_fn_exp()`, `sas_fn_fact()`, `sas_fn_floor()`,
`sas_fn_floorz()`, `sas_fn_gamma()`, `sas_fn_gcd()`, `sas_fn_ifn()`,
`sas_fn_int()`, `sas_fn_intz()`, `sas_fn_lcm()`, `sas_fn_lgamma()`,
`sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`, `sas_fn_logbeta()`,
`sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`, `sas_fn_round()`,
`sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`, `sas_fn_sin()`,
`sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`, `sas_fn_tanh()`,
`sas_fn_whichn()`

## Examples

``` r
# ARSIN: each call is explained above it and followed by its result

# The arcsine of 0.5 is pi/6 radians.
sas_fn_arsin(0.5) # arsin(0.5) = 0.523598775598299
#> [1] 0.5235988

# The arcsine of -1 is -pi/2 radians.
sas_fn_arsin(-1) # arsin(-1) = -1.5707963267949
#> [1] -1.570796

# A missing argument gives a missing result.
sas_fn_arsin(NA_real_) # arsin(.) = .
#> [1] NA

# 1.5 is outside the domain from -1 to 1, so the result is missing (with a note
# in the log).
sas_fn_arsin(1.5) # arsin(1.5) = .
#> Warning: NOTE: Invalid argument to function ARSIN(1.5).
#> [1] NA
```
