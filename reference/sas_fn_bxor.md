# SAS `BXOR(argument-1, argument-2)`

Bitwise exclusive OR. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - a:
    
    Numeric value treated as an unsigned 32-bit integer (0 to
    4294967295); non-integers and values outside that range are invalid.
    Missing gives missing.

  - b:
    
    Numeric value treated as an unsigned 32-bit integer (0 to
    4294967295); non-integers and values outside that range are invalid.
    Missing gives missing.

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
`sas_fn_bnot()`, `sas_fn_bor()`, `sas_fn_brshift()`, `sas_fn_exist()`,
`sas_fn_input()`, `sas_fn_inputc()`, `sas_fn_inputn()`,
`sas_fn_missing()`, `sas_fn_nvalid()`, `sas_fn_prxchange()`,
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# BXOR: each call is explained above it and followed by its result

# Bitwise exclusive OR of 1100 (12) and 1010 (10) is 0110, which is 6.
sas_fn_bxor(12, 10) # bxor(12, 10) = 6
#> [1] 6

# The exclusive OR of a value with itself is always 0.
sas_fn_bxor(5, 5) # bxor(5, 5) = 0
#> [1] 0

# A missing argument gives a missing result.
sas_fn_bxor(NA_real_, 1) # bxor(., 1) = .
#> Warning: NOTE: Mathematical operations could not be performed. The result of the operation has been set to a missing value.
#> [1] NA
```
