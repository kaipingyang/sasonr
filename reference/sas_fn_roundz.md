# SAS `ROUNDZ(argument <, rounding-unit>)`

Rounds to a multiple of the unit, ties to even, without fuzz. See the
[SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value. A missing value (`.` or a special missing value such
    as `.A`) gives a missing result.

  - unit:
    
    Optional positive rounding unit, default 1; the result is the
    multiple of the unit nearest to `x`. No fuzzing is applied, and
    exact ties are rounded to the even multiple.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

No fuzz; ties go to the even multiple; the result is the decimal
multiple.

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
`sas_fn_perm()`, `sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# ROUNDZ: each call is explained above it and followed by its result

# ROUNDZ rounds an exact tie to the even integer: 2.5 gives 2.
sas_fn_roundz(2.5) # roundz(2.5) = 2
#> [1] 2

# The second argument is the rounding unit; 2.45 rounded to a multiple of 0.1
# gives 2.4.
sas_fn_roundz(2.45, 0.1) # roundz(2.45, 0.1) = 2.4
#> [1] 2.4

# ROUNDZ uses no fuzzing, and 1.005 is stored slightly below 1.005 in binary,
# so it rounds down to 1.
sas_fn_roundz(1.005, 0.01) # roundz(1.005, 0.01) = 1
#> [1] 1

# -3.5 is halfway between -4 and -3, so the even integer -4 is chosen.
sas_fn_roundz(-3.5) # roundz(-3.5) = -4
#> [1] -4

# A missing argument gives a missing result.
sas_fn_roundz(NA_real_) # roundz(.) = .
#> [1] NA
```
