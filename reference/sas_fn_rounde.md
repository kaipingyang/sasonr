# SAS `ROUNDE(argument <, rounding-unit>)`

Rounds to a multiple of the unit, ties to even, with fuzz. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value. A missing value (`.` or a special missing value such
    as `.A`) gives a missing result.

  - unit:
    
    Optional positive rounding unit, default 1; the result is the
    multiple of the unit nearest to `x`. Exact ties are rounded to the
    even multiple.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Ties go to the even multiple as in `base::round()`, but with the same
fuzz as ROUND, and the result is the decimal multiple.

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
`sas_fn_perm()`, `sas_fn_round()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# ROUNDE: each call is explained above it and followed by its result

# ROUNDE rounds a value exactly halfway between two integers to the even one:
# 2.5 gives 2.
sas_fn_rounde(2.5) # rounde(2.5) = 2
#> [1] 2

# 3.5 is halfway between 3 and 4, so the even integer 4 is chosen.
sas_fn_rounde(3.5) # rounde(3.5) = 4
#> [1] 4

# -2.5 is halfway between -3 and -2, so the even integer -2 is chosen.
sas_fn_rounde(-2.5) # rounde(-2.5) = -2
#> [1] -2

# The second argument is the rounding unit: 2.45 is halfway between 2.4 and
# 2.5, so the even multiple 2.4 is chosen.
sas_fn_rounde(2.45, 0.1) # rounde(2.45, 0.1) = 2.4
#> [1] 2.4

# A missing argument gives a missing result.
sas_fn_rounde(NA_real_) # rounde(.) = .
#> [1] NA
```
