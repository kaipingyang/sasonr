# SAS `COMB(n, r)`

Number of combinations. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - n:
    
    Total number of elements, a nonnegative integer. Missing gives
    missing.

  - r:
    
    Number of chosen elements, an integer from 0 to `n`. Missing gives
    missing.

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
`sas_fn_coalesce()`, `sas_fn_constant()`, `sas_fn_cos()`,
`sas_fn_cosh()`, `sas_fn_divide()`, `sas_fn_exp()`, `sas_fn_fact()`,
`sas_fn_floor()`, `sas_fn_floorz()`, `sas_fn_gamma()`, `sas_fn_gcd()`,
`sas_fn_ifn()`, `sas_fn_int()`, `sas_fn_intz()`, `sas_fn_lcm()`,
`sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# COMB: each call is explained above it and followed by its result

# COMB is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# The number of ways to choose 2 items out of 5 is 10.
sas_fn_comb(5, 2) # comb(5, 2) = 10
#> Warning: sasonr: function COMB is approximate
#> This warning is displayed once per session.
#> [1] 10

# There is exactly one way to choose 0 items.
sas_fn_comb(10, 0) # comb(10, 0) = 1
#> [1] 1

# The number of different 5-card hands from a 52-card deck.
sas_fn_comb(52, 5) # comb(52, 5) = 2598960
#> [1] 2598960

# A missing argument gives a missing result.
sas_fn_comb(NA_real_, 2) # comb(., 2) = .
#> Warning: NOTE: Mathematical operations could not be performed. The result of the operation has been set to a missing value.
#> [1] NA

options(old)
```
