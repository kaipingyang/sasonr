# SAS `DIVIDE(x, y)`

Division that returns special missing values for division by zero. See
the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - a:
    
    Numeric dividend (SAS x). Missing gives missing.

  - b:
    
    Numeric divisor (SAS y). Division by 0 gives the special missing
    value .I for a positive dividend, .M for a negative one, and . for
    0/0, without a log note.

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
`sas_fn_cos()`, `sas_fn_cosh()`, `sas_fn_exp()`, `sas_fn_fact()`,
`sas_fn_floor()`, `sas_fn_floorz()`, `sas_fn_gamma()`, `sas_fn_gcd()`,
`sas_fn_ifn()`, `sas_fn_int()`, `sas_fn_intz()`, `sas_fn_lcm()`,
`sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# DIVIDE: each call is explained above it and followed by its result

# DIVIDE returns x / y, here 0.5.
sas_fn_divide(1, 2) # divide(1, 2) = 0.5
#> [1] 0.5

# Dividing a positive number by 0 gives the special missing value .I (plus
# infinity) instead of an error.
sas_fn_divide(1, 0) # divide(1, 0) = .I
#> [1] NaN

# Dividing a negative number by 0 gives the special missing value .M (minus
# infinity).
sas_fn_divide(-1, 0) # divide(-1, 0) = .M
#> [1] NaN

# 0 / 0 is undefined, so the result is the ordinary missing value.
sas_fn_divide(0, 0) # divide(0, 0) = .
#> [1] NA

# A missing argument gives a missing result.
sas_fn_divide(NA_real_, 2) # divide(., 2) = .
#> [1] NA
```
