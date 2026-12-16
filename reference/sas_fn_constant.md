# SAS `CONSTANT(constant <, parameter>)`

Mathematical and machine constants. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - name:
    
    Character name of the constant, not case sensitive: 'PI', 'E',
    'EULER', 'BIG', 'LOGBIG', 'SQRTBIG', 'SMALL', 'LOGSMALL',
    'SQRTSMALL', 'MACEPS', 'LOGMACEPS', 'SQRTMACEPS' or 'EXACTINT'.

  - p:
    
    Optional numeric parameter, used only by 'EXACTINT': the number of
    bytes (integer from 3 to 8); without it 'EXACTINT' refers to 8
    bytes.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Missing arguments (including special missing values) give an ordinary
missing value and are reported in the log; R propagates NA/NaN silently
and has no special missing values.

## Character NA

A character `NA` counts as the blank value `" "`: sasonr has no
character missing value apart from blank, so `NA_character_` gives the
result of a blank argument, element by element. A numeric `NA` is the
numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is
the blank value in a character argument and the numeric missing value in
a numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## See also

Other numeric functions: `sas_fn_abs()`, `sas_fn_arcos()`,
`sas_fn_arsin()`, `sas_fn_atan()`, `sas_fn_atan2()`, `sas_fn_beta()`,
`sas_fn_ceil()`, `sas_fn_ceilz()`, `sas_fn_choosen()`,
`sas_fn_coalesce()`, `sas_fn_comb()`, `sas_fn_cos()`, `sas_fn_cosh()`,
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
# CONSTANT: each call is explained above it and followed by its result

# CONSTANT('PI') returns the mathematical constant pi.
sas_fn_constant("PI") # constant('PI') = 3.14159265358979
#> [1] 3.141593

# 'E' returns the base of the natural logarithm.
sas_fn_constant("E") # constant('E') = 2.71828182845905
#> [1] 2.718282

# 'EULER' returns Euler's constant, about 0.5772.
sas_fn_constant("EULER") # constant('EULER') = 0.577215664901533
#> [1] 0.5772157

# 'MACEPS' returns the machine precision of double-precision numbers, 2 to the
# power -52.
sas_fn_constant("MACEPS") # constant('MACEPS') = 2.22044604925031e-16
#> [1] 2.220446e-16

# 'BIG' returns the largest double-precision number.
sas_fn_constant("BIG") # constant('BIG') = 1.79769313486232e+308
#> [1] 1.797693e+308
```
