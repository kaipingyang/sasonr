# SAS `LGAMMA(argument)`

Natural logarithm of the gamma function. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Positive numeric value. Missing gives missing.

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
`sas_fn_lcm()`, `sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# LGAMMA: each call is explained above it and followed by its result

# LGAMMA is the natural log of the gamma function: for 10 it is log(9!).
sas_fn_lgamma(10) # lgamma(10) = 12.8018274800815
#> [1] 12.80183

# LGAMMA(0.5) is the log of the square root of pi.
sas_fn_lgamma(0.5) # lgamma(0.5) = 0.5723649429247
#> [1] 0.5723649

# LGAMMA is convenient for large arguments: log(99!) is about 359.13.
sas_fn_lgamma(100) # lgamma(100) = 359.134205369575
#> [1] 359.1342

# A missing argument gives a missing result.
sas_fn_lgamma(NA_real_) # lgamma(.) = .
#> [1] NA
```
