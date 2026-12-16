# SAS `WHICHN(argument, value-1 <, ..., value-n>)`

Index of the first matching numeric value. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value to look up. A missing value gives a missing result.

  - ...:
    
    Numeric values; the result is the index of the first one equal to
    `x`, or 0.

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
`sas_fn_tan()`, `sas_fn_tanh()`

## Examples

``` r
# WHICHN: each call is explained above it and followed by its result

# WHICHN returns the index of the first value equal to the first argument: 2 is
# the 2nd value.
sas_fn_whichn(2, 1, 2, 3) # whichn(2, 1, 2, 3) = 2
#> [1] 2

# No value matches, so the result is 0.
sas_fn_whichn(9, 1, 2) # whichn(9, 1, 2) = 0
#> [1] 0

# A missing first argument gives a missing result, even though . appears in the
# list.
sas_fn_whichn(NA_real_, 1, NA_real_, 3) # whichn(., 1, ., 3) = .
#> [1] NA
```
