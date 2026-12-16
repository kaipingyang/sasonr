# SAS `MOD(dividend, divisor)`

Remainder, with fuzz; sign of the dividend. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - a:
    
    Numeric dividend; the remainder has its sign. Missing gives missing.

  - b:
    
    Numeric divisor. 0 gives missing with a note in the log. The
    computation is fuzzed to correct for binary rounding.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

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
`sas_fn_log2()`, `sas_fn_logbeta()`, `sas_fn_modz()`, `sas_fn_perm()`,
`sas_fn_round()`, `sas_fn_rounde()`, `sas_fn_roundz()`, `sas_fn_sign()`,
`sas_fn_sin()`, `sas_fn_sinh()`, `sas_fn_sqrt()`, `sas_fn_tan()`,
`sas_fn_tanh()`, `sas_fn_whichn()`

## Examples

``` r
# MOD: each call is explained above it and followed by its result

# The remainder of 10 divided by 3 is 1.
sas_fn_mod(10, 3) # mod(10, 3) = 1
#> [1] 1

# The remainder has the sign of the dividend: -1.
sas_fn_mod(-10, 3) # mod(-10, 3) = -1
#> [1] -1

# With a negative divisor and a positive dividend the remainder is positive: 1.
sas_fn_mod(10, -3) # mod(10, -3) = 1
#> [1] 1

# MOD also works with non-integers: 5.5 - 2*2 = 1.5.
sas_fn_mod(5.5, 2) # mod(5.5, 2) = 1.5
#> [1] 1.5

# MOD is fuzzed: 0.3 / 0.1 is treated as exactly 3, so the remainder is 0.
sas_fn_mod(0.3, 0.1) # mod(0.3, 0.1) = 0
#> [1] 0

# Division by 0 gives a missing result (with a note in the log).
sas_fn_mod(10, 0) # mod(10, 0) = .
#> Warning: NOTE: Mathematical operations could not be performed. The result of the operation has been set to a missing value.
#> [1] NA
```
