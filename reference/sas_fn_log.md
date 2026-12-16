# SAS `LOG(argument)`

Natural logarithm. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Positive numeric value. 0 or a negative value gives missing with a
    note in the log; missing gives missing.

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
`sas_fn_lcm()`, `sas_fn_lgamma()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# LOG: each call is explained above it and followed by its result

# The natural logarithm of 10.
sas_fn_log(10) # log(10) = 2.30258509299405
#> [1] 2.302585

# The logarithm of 1 is 0.
sas_fn_log(1) # log(1) = 0
#> [1] 0

# The logarithm of 0 is undefined, so the result is missing (with a note in the
# log).
sas_fn_log(0) # log(0) = .
#> Warning: NOTE: Invalid argument to function LOG(0).
#> [1] NA

# The logarithm of a negative number is undefined, so the result is missing
# (with a note in the log).
sas_fn_log(-1) # log(-1) = .
#> Warning: NOTE: Invalid argument to function LOG(-1).
#> [1] NA

# A missing argument gives a missing result.
sas_fn_log(NA_real_) # log(.) = .
#> [1] NA
```
