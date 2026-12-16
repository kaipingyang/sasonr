# SAS `BETA(a, b)`

Beta function. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - a:
    
    First shape parameter, a positive number. Missing gives missing.

  - b:
    
    Second shape parameter, a positive number. Missing gives missing.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Missing arguments (including special missing values) give an ordinary
missing value and are reported in the log; R propagates NA/NaN silently
and has no special missing values.

## See also

Other numeric functions: `sas_fn_abs()`, `sas_fn_arcos()`,
`sas_fn_arsin()`, `sas_fn_atan()`, `sas_fn_atan2()`, `sas_fn_ceil()`,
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
# BETA: each call is explained above it and followed by its result

# BETA is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# The beta function B(2, 3) = Gamma(2) * Gamma(3) / Gamma(5) = 1/12.
sas_fn_beta(2, 3) # beta(2, 3) = 0.0833333333333333
#> Warning: sasonr: function BETA is approximate
#> This warning is displayed once per session.
#> [1] 0.08333333

# B(1, 1) equals 1.
sas_fn_beta(1, 1) # beta(1, 1) = 1
#> [1] 1

# A missing argument gives a missing result.
sas_fn_beta(NA_real_, 1) # beta(., 1) = .
#> Warning: NOTE: Mathematical operations could not be performed. The result of the operation has been set to a missing value.
#> [1] NA

options(old)
```
