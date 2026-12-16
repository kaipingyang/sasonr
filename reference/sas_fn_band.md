# SAS `BAND(argument-1, argument-2)`

Bitwise AND of two nonnegative integers. See the [SAS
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

Other special functions: `sas_fn_blshift()`, `sas_fn_bnot()`,
`sas_fn_bor()`, `sas_fn_brshift()`, `sas_fn_bxor()`, `sas_fn_exist()`,
`sas_fn_input()`, `sas_fn_inputc()`, `sas_fn_inputn()`,
`sas_fn_missing()`, `sas_fn_nvalid()`, `sas_fn_prxchange()`,
`sas_fn_prxmatch()`, `sas_fn_prxparse()`, `sas_fn_put()`,
`sas_fn_putc()`, `sas_fn_putn()`

## Examples

``` r
# BAND: each call is explained above it and followed by its result

# Bitwise AND of 1100 (12) and 1010 (10) keeps only the common bit 1000, which
# is 8.
sas_fn_band(12, 10) # band(12, 10) = 8
#> [1] 8

# ANDing with 15 (binary 1111) keeps the low four bits of 255, giving 15.
sas_fn_band(255, 15) # band(255, 15) = 15
#> [1] 15

# A missing argument gives a missing result.
sas_fn_band(NA_real_, 1) # band(., 1) = .
#> Warning: NOTE: Mathematical operations could not be performed. The result of the operation has been set to a missing value.
#> [1] NA
```
