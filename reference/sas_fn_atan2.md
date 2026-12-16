# SAS `ATAN2(argument-1, argument-2)`

Arctangent of the quotient of two arguments. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - y:
    
    Numeric y coordinate (SAS argument-1). A missing value gives a
    missing result.

  - x:
    
    Numeric x coordinate (SAS argument-2); the signs of `y` and `x`
    select the quadrant of the angle in (-pi, pi\]. A missing value
    gives a missing result.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Missing arguments (including special missing values) give an ordinary
missing value and are reported in the log; R propagates NA/NaN silently
and has no special missing values.

## See also

Other numeric functions: `sas_fn_abs()`, `sas_fn_arcos()`,
`sas_fn_arsin()`, `sas_fn_atan()`, `sas_fn_beta()`, `sas_fn_ceil()`,
`sas_fn_ceilz()`, `sas_fn_choosen()`, `sas_fn_coalesce()`,
`sas_fn_comb()`, `sas_fn_constant()`, `sas_fn_cos()`, `sas_fn_cosh()`,
`sas_fn_divide()`, `sas_fn_exp()`, `sas_fn_fact()`, `sas_fn_floor()`,
`sas_fn_floorz()`, `sas_fn_gamma()`, `sas_fn_gcd()`, `sas_fn_ifn()`,
`sas_fn_int()`, `sas_fn_intz()`, `sas_fn_lcm()`, `sas_fn_lgamma()`,
`sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`, `sas_fn_logbeta()`,
`sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`, `sas_fn_round()`,
`sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`, `sas_fn_sin()`,
`sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`, `sas_fn_tanh()`,
`sas_fn_whichn()`

## Examples

``` r
# ATAN2: each call is explained above it and followed by its result

# ATAN2(y, x) is the angle of the point (x, y); for (1, 1) it is pi/4 radians.
sas_fn_atan2(1, 1) # atan2(1, 1) = 0.785398163397448
#> [1] 0.7853982

# The point x = -1, y = 1 lies in the second quadrant, so the angle is 3*pi/4.
sas_fn_atan2(1, -1) # atan2(1, -1) = 2.35619449019234
#> [1] 2.356194

# With both coordinates negative the point lies in the third quadrant, so the
# angle is -3*pi/4.
sas_fn_atan2(-1, -1) # atan2(-1, -1) = -2.35619449019234
#> [1] -2.356194

# A missing argument gives a missing result.
sas_fn_atan2(NA_real_, 1) # atan2(., 1) = .
#> [1] NA
```
