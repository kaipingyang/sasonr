# SAS `BNOT(argument)`

Bitwise NOT. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - a:
    
    Numeric value treated as an unsigned 32-bit integer (0 to
    4294967295); non-integers and values outside that range are invalid.
    Missing gives missing. All 32 bits are inverted.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which
base R has no counterpart for.

## See also

Other special functions: `sas_fn_band()`, `sas_fn_blshift()`,
`sas_fn_bor()`, `sas_fn_brshift()`, `sas_fn_bxor()`, `sas_fn_exist()`,
`sas_fn_input()`, `sas_fn_inputc()`, `sas_fn_inputn()`,
`sas_fn_missing()`, `sas_fn_nvalid()`, `sas_fn_prxchange()`,
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# BNOT: each call is explained above it and followed by its result

# BNOT flips all 32 bits, so the complement of 0 is 2 to the power 32 minus 1 =
# 4294967295.
sas_fn_bnot(0) # bnot(0) = 4294967295
#> [1] 4294967295

# The complement of a value with all 32 bits set is 0.
sas_fn_bnot(4294967295) # bnot(4294967295) = 0
#> [1] 0

# A missing argument gives a missing result.
sas_fn_bnot(NA_real_) # bnot(.) = .
#> Warning: NOTE: Invalid argument to function BNOT(.).
#> [1] NA
```
