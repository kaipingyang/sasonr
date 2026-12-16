# SAS `CHOOSEN(index, value-1 <, ..., value-n>)`

Numeric value selected by index. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - k:
    
    Numeric index of the value to return. A negative index counts from
    the end of the list (-1 is the last); 0, missing, or an index beyond
    the list gives a missing result with a note in the log.

  - ...:
    
    Numeric values to choose from.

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
`sas_fn_ceil()`, `sas_fn_ceilz()`, `sas_fn_coalesce()`, `sas_fn_comb()`,
`sas_fn_constant()`, `sas_fn_cos()`, `sas_fn_cosh()`, `sas_fn_divide()`,
`sas_fn_exp()`, `sas_fn_fact()`, `sas_fn_floor()`, `sas_fn_floorz()`,
`sas_fn_gamma()`, `sas_fn_gcd()`, `sas_fn_ifn()`, `sas_fn_int()`,
`sas_fn_intz()`, `sas_fn_lcm()`, `sas_fn_lgamma()`, `sas_fn_log()`,
`sas_fn_log10()`, `sas_fn_log2()`, `sas_fn_logbeta()`, `sas_fn_mod()`,
`sas_fn_modz()`, `sas_fn_perm()`, `sas_fn_round()`, `sas_fn_rounde()`,
`sas_fn_roundz()`, `sas_fn_sign()`, `sas_fn_sin()`, `sas_fn_sinh()`,
`sas_fn_sqrt()`, `sas_fn_tan()`, `sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# CHOOSEN: each call is explained above it and followed by its result

# Index 2 selects the second value, 20.
sas_fn_choosen(2, 10, 20, 30) # choosen(2, 10, 20, 30) = 20
#> [1] 20

# A negative index counts from the end of the list: -1 selects the last value,
# 30.
sas_fn_choosen(-1, 10, 20, 30) # choosen(-1, 10, 20, 30) = 30
#> [1] 30

# Index 5 is beyond the two values given, so the result is missing (with a note
# in the log).
sas_fn_choosen(5, 1, 2) # choosen(5, 1, 2) = .
#> Warning: NOTE: Invalid argument to function CHOOSEN(5,1,2).
#> [1] NA
```
