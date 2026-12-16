# Arithmetic operators with their places (translated code)

The kernels of `sas_add()`, `sas_div()`, `sas_pow()` and `sas_neg()`
with the execution arguments of translated code: the place of the
operator for the missing-value and math NOTEs of the step.

## Usage

``` r
sas_rt_arith(
  a,
  b,
  op,
  .at = NULL,
  .exact = TRUE,
  .gen_a = FALSE,
  .gen_b = FALSE
)

sas_rt_div(a, b, .at = NULL, .exact = TRUE, .gen_a = FALSE, .gen_b = FALSE)

sas_rt_pow(a, b, .at = NULL, .exact = TRUE, .count = TRUE)

sas_rt_neg(x, .at = NULL, .exact = TRUE, .gen_a = FALSE)
```

## Arguments

  - a, b, x:
    
    The operands.

  - op:
    
    `"+"`, `"-"` or `"*"`.

  - .at:
    
    `c(line, column)` of the operator (of the operand for the unary
    minus).

  - .exact:
    
    `FALSE` when vectorised code may over-count.

  - .gen\_a, .gen\_b:
    
    The operand is the missing result of an earlier operation.

## Value

A numeric vector.
