# SAS `EXP(argument)`

Exponential function. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value. A missing value (`.` or a special missing value such
    as `.A`) gives a missing result. Results that overflow give missing
    with a note in the log.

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
`sas_fn_cos()`, `sas_fn_cosh()`, `sas_fn_divide()`, `sas_fn_fact()`,
`sas_fn_floor()`, `sas_fn_floorz()`, `sas_fn_gamma()`, `sas_fn_gcd()`,
`sas_fn_ifn()`, `sas_fn_int()`, `sas_fn_intz()`, `sas_fn_lcm()`,
`sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# EXP: each call is explained above it and followed by its result

# EXP is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# exp(1) is the constant e.
sas_fn_exp(1) # exp(1) = 2.71828182845905
#> Warning: sasonr: function EXP is approximate
#> This warning is displayed once per session.
#> [1] 2.718282

# exp(0) is 1.
sas_fn_exp(0) # exp(0) = 1
#> [1] 1

# exp(-1) is 1/e.
sas_fn_exp(-1) # exp(-1) = 0.367879441171442
#> [1] 0.3678794

# A missing argument gives a missing result.
sas_fn_exp(NA_real_) # exp(.) = .
#> [1] NA

# exp(1000) overflows the largest double-precision number, so the result is
# missing (with a note in the log).
sas_fn_exp(1000) # exp(1000) = .
#> Warning: NOTE: Invalid argument to function EXP(1000).
#> [1] NA

options(old)
```
