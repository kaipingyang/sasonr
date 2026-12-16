# SAS `ROUND(argument <, rounding-unit>)`

Rounds half away from zero to a multiple of the unit, with fuzz. See the
[SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value. A missing value (`.` or a special missing value such
    as `.A`) gives a missing result.

  - unit:
    
    Optional positive rounding unit, default 1; the result is the
    multiple of the unit nearest to `x`. Ties are rounded away from
    zero, with fuzzing to correct for binary representation.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Rounds half away from zero with a fuzz of about 1e-12 relative and
returns the double nearest to the decimal multiple; `base::round()`
rounds half to even on the binary value.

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
`sas_fn_perm()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# ROUND: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# Round to the nearest integer: halves go away from zero.
sas_fn_round(2.5) # round(2.5) = 3
#> [1] 3

# Negative halves also go away from zero: -3.
sas_fn_round(-2.5) # round(-2.5) = -3
#> [1] -3

# Rounding unit 0.1: ROUND treats 2.45 as the exact decimal, so 2.5 (base R
# gives 2.4).
sas_fn_round(2.45, 0.1) # round(2.45,0.1) = 2.5
#> [1] 2.5

# Rounding unit 0.01: 1.005 gives 1.01.
sas_fn_round(1.005, 0.01) # round(1.005,0.01) = 1.01
#> [1] 1.01

# Rounding unit 100: the nearest multiple of 100.
sas_fn_round(1234.5678, 100) # round(1234.5678,100) = 1200
#> [1] 1200

# A rounding unit of 1/3: the nearest multiple of 1/3.
sas_fn_round(2 / 3, 1 / 3) # round(2/3,1/3) = 0.66666666666666
#> [1] 0.6666667
```
