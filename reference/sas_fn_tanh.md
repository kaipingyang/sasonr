# SAS `TANH(argument)`

Hyperbolic tangent. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value (any real number). A missing value gives a missing
    result.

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
`sas_fn_fact()`, `sas_fn_floor()`, `sas_fn_floorz()`, `sas_fn_gamma()`,
`sas_fn_gcd()`, `sas_fn_ifn()`, `sas_fn_int()`, `sas_fn_intz()`,
`sas_fn_lcm()`, `sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`,
`sas_fn_log2()`, `sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`,
`sas_fn_perm()`, `sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`,
`sas_fn_sign()`, `sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`,
`sas_fn_tan()`, `sas_fn_whichn()`

## Examples

``` r
# TANH: each call is explained above it and followed by its result

# TANH is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# The hyperbolic tangent of 0 is 0.
sas_fn_tanh(0) # tanh(0) = 0
#> Warning: sasonr: function TANH is approximate
#> This warning is displayed once per session.
#> [1] 0

# The hyperbolic tangent of 1.
sas_fn_tanh(1) # tanh(1) = 0.761594155955765
#> [1] 0.7615942

# The hyperbolic tangent approaches 1 for large arguments; at 20 it equals 1 in
# double precision.
sas_fn_tanh(20) # tanh(20) = 1
#> [1] 1

# A missing argument gives a missing result.
sas_fn_tanh(NA_real_) # tanh(.) = .
#> [1] NA

options(old)
```
