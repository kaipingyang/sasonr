# Evaluate a macro expression

Evaluate a macro expression

## Usage

``` r
mac_eval(text, float = FALSE, what = "%EVAL", ses = NULL, cond = NULL)
```

## Arguments

  - text:
    
    Resolved expression text.

  - float:
    
    `FALSE` for %EVAL (integer arithmetic), `TRUE` for %SYSEVALF.

  - ses:
    
    The macro session: under MINOPERATOR (mac\_in\_opts()) the IN and
    `#` operators are recognised.

## Value

A list with `kind` ("num" or "str") and `value`.
