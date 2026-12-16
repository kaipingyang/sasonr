# SAS `GAMMA(argument)`

Gamma function. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value; must not be 0 or a negative integer (poles), which
    give missing with a note in the log. Missing gives missing.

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
`sas_fn_arsin()`, `sas_fn_atan()`, `sas_fn_atan2()`, `sas_fn_beta()`,
`sas_fn_ceil()`, `sas_fn_ceilz()`, `sas_fn_choosen()`,
`sas_fn_coalesce()`, `sas_fn_comb()`, `sas_fn_constant()`,
`sas_fn_cos()`, `sas_fn_cosh()`, `sas_fn_divide()`, `sas_fn_exp()`,
`sas_fn_fact()`, `sas_fn_floor()`, `sas_fn_floorz()`, `sas_fn_gcd()`,
`sas_fn_ifn()`, `sas_fn_int()`, `sas_fn_intz()`, `sas_fn_lcm()`,
`sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# GAMMA: each call is explained above it and followed by its result

# For a positive integer n, GAMMA(n) = (n-1)!, so GAMMA(5) = 24.
sas_fn_gamma(5) # gamma(5) = 24
#> [1] 24

# GAMMA(0.5) equals the square root of pi.
sas_fn_gamma(0.5) # gamma(0.5) = 1.77245385090552
#> [1] 1.772454

# The gamma function is also defined for negative non-integers.
sas_fn_gamma(-1.5) # gamma(-1.5) = 2.36327180120735
#> [1] 2.363272

# A missing argument gives a missing result.
sas_fn_gamma(NA_real_) # gamma(.) = .
#> [1] NA

# The gamma function has a pole at 0, so the result is missing (with a note in
# the log).
sas_fn_gamma(0) # gamma(0) = .
#> Warning: NOTE: Invalid argument to function GAMMA(0).
#> [1] NA
```
