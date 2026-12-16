# SAS `COALESCE(argument-1 <, ..., argument-n>)`

First non-missing numeric argument. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - ...:
    
    Numeric values; the first one that is not `.` or a special missing
    value is returned. If all are missing the result is missing.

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
`sas_fn_ceil()`, `sas_fn_ceilz()`, `sas_fn_choosen()`, `sas_fn_comb()`,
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
# COALESCE: each call is explained above it and followed by its result

# COALESCE returns the first nonmissing argument, 2.
sas_fn_coalesce(NA_real_, 2, 3) # coalesce(., 2, 3) = 2
#> [1] 2

# All arguments are missing, so the result is missing.
sas_fn_coalesce(NA_real_, NA_real_) # coalesce(., .) = .
#> [1] NA

# Special missing values (.A, ._) are skipped like ., so the first nonmissing
# value is 5.
sas_fn_coalesce(sas_missing(".A"), sas_missing("._"), 5) # coalesce(.A, ._, 5) = 5
#> [1] 5
```
