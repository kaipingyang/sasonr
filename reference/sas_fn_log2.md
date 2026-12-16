# SAS `LOG2(argument)`

Base-2 logarithm. See the [SAS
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
`sas_fn_lcm()`, `sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# LOG2: each call is explained above it and followed by its result

# The base-2 logarithm of 8 is 3.
sas_fn_log2(8) # log2(8) = 3
#> [1] 3

# The base-2 logarithm of 10.
sas_fn_log2(10) # log2(10) = 3.32192809488736
#> [1] 3.321928

# The base-2 logarithm of 0.5 is -1.
sas_fn_log2(0.5) # log2(0.5) = -1
#> [1] -1

# The logarithm of a negative number is undefined, so the result is missing
# (with a note in the log).
sas_fn_log2(-1) # log2(-1) = .
#> Warning: NOTE: Invalid argument to function LOG2(-1).
#> [1] NA
```
