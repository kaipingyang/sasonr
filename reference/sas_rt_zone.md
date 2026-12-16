# Arithmetic evaluated as one unit (translated code)

`sas_rt_zone(f)` runs `f(.z)`, the code of the arithmetic of an
assignment whose evaluation may stop at a missing value made by an
operation: `.z` holds the rows still running (`live`) and the rows with
such a missing value (`f`). `sas_rt_zop()` is a binary operator of it
(`a`, `b` are evaluated in turn, with the checks `.jl`, `.jr` after
them), `sas_rt_zneg()` its unary minus, `sas_rt_zatom()` an operand
evaluated only on the rows still running. Rows where it stopped are
missing.

## Usage

``` r
sas_rt_zone(f)

sas_rt_zop(.z, a, b, op, .at = NULL, .jl = FALSE, .jr = FALSE, .exact = TRUE)

sas_rt_zneg(.z, x, .at = NULL, .exact = TRUE)

sas_rt_zatom(.z, fn)
```

## Arguments

  - f, fn:
    
    A function of `.z` (of the rows `i` for `sas_rt_zatom()`).

  - .z:
    
    The state of the unit.

  - a, b, x:
    
    The operands.

  - op:
    
    The operator: `"+"`, `"-"`, `"*"`, `"/"`, `"**"`, `"min"`, `"max"`.

  - .at:
    
    `c(line, column)` of the place.

  - .jl, .jr:
    
    Check after the left / right operand.

  - .exact:
    
    `FALSE` when vectorised code may over-count.

## Value

A numeric vector.
