# SAS `IFN(condition, true, false <, missing>)`

Numeric value chosen by a condition. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - cond:
    
    Numeric condition: nonzero and nonmissing is true, 0 is false,
    missing selects `m`.

  - a:
    
    Numeric value returned when the condition is true.

  - b:
    
    Numeric value returned when the condition is false.

  - m:
    
    Optional numeric value returned when the condition is missing; when
    omitted, `b` is returned.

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
`sas_fn_gcd()`, `sas_fn_int()`, `sas_fn_intz()`, `sas_fn_lcm()`,
`sas_fn_lgamma()`, `sas_fn_log()`, `sas_fn_log10()`, `sas_fn_log2()`,
`sas_fn_logbeta()`, `sas_fn_mod()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# IFN: each call is explained above it and followed by its result

# A true (nonzero, nonmissing) condition returns the second argument.
sas_fn_ifn(1, 10, 20) # ifn(1, 10, 20) = 10
#> [1] 10

# A condition of 0 is false, so the third argument is returned.
sas_fn_ifn(0, 10, 20) # ifn(0, 10, 20) = 20
#> [1] 20

# A missing condition returns the optional fourth argument.
sas_fn_ifn(NA_real_, 10, 20, 99) # ifn(., 10, 20, 99) = 99
#> [1] 99

# Any nonzero, nonmissing value, including a negative number, counts as true.
sas_fn_ifn(-1, 10, 20) # ifn(-1, 10, 20) = 10
#> [1] 10
```
