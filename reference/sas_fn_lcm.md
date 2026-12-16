# SAS `LCM(x-1 <, ..., x-n>)`

Least common multiple. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Integer values. Any missing argument gives a missing result.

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
`sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# LCM: each call is explained above it and followed by its result

# The least common multiple of 4 and 6 is 12.
sas_fn_lcm(4, 6) # lcm(4, 6) = 12
#> [1] 12

# The least common multiple of 3, 5 and 7 is 105.
sas_fn_lcm(3, 5, 7) # lcm(3, 5, 7) = 105
#> [1] 105

# A missing argument gives a missing result.
sas_fn_lcm(4, NA_real_) # lcm(4, .) = .
#> Warning: NOTE: Mathematical operations could not be performed. The result of the operation has been set to a missing value.
#> [1] NA
```
