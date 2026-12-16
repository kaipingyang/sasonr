# SAS `PERM(n <, r>)`

Number of permutations. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - n:
    
    Total number of elements, a nonnegative integer. Missing gives
    missing.

  - r:
    
    Optional number of elements arranged, an integer from 0 to `n`; when
    omitted the result is n\!.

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
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# PERM: each call is explained above it and followed by its result

# PERM is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# The number of ordered arrangements of 2 items out of 5 is 5 * 4 = 20.
sas_fn_perm(5, 2) # perm(5, 2) = 20
#> Warning: sasonr: function PERM is approximate
#> This warning is displayed once per session.
#> [1] 20

# With r omitted, PERM(n) is n! = 120.
sas_fn_perm(5) # perm(5) = 120
#> [1] 120

# There is exactly one way to arrange 0 items.
sas_fn_perm(10, 0) # perm(10, 0) = 1
#> [1] 1

# A missing argument gives a missing result.
sas_fn_perm(NA_real_, 2) # perm(., 2) = .
#> [1] NA

options(old)
```
