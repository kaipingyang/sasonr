# Long chains of operations (translated code)

Translated code writes a chain of many operations of one family (`a + b
+ c + ...`, or the nesting `a + (b + (c + ...))`) as one fold instead of
nested calls. `sas_rt_lfold(.init, ...)` evaluates `.init`, then each
operation in `...` in turn with `.sas_acc` bound to the result so far.
`sas_rt_rfold(.ops, ...)` takes the evaluated operands of a right-nested
chain (the left operands from the outside in, then the innermost
operation) and applies the operations in `...` from the inside out, each
with `.sas_lhs` (its left operand) and `.sas_acc` (the result inside
it). The operations are evaluated in the frame of the call.

## Usage

``` r
sas_rt_lfold(.init, ...)

sas_rt_rfold(.ops, ...)
```

## Arguments

  - .init:
    
    The innermost operand of a left-nested chain.

  - ...:
    
    The operations, unevaluated (a long chain gives them in groups,
    `list()` calls of up to 128 operations).

  - .ops:
    
    The operands of a right-nested chain.

## Value

The value of the chain.
