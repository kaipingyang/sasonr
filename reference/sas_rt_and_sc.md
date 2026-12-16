# AND / OR that evaluate the right operand only where needed

AND / OR that evaluate the right operand only where needed

## Usage

``` r
sas_rt_and_sc(a, b, pre)

sas_rt_or_sc(a, b, pre)
```

## Arguments

  - a:
    
    The left operand.

  - b:
    
    A function of the rows to evaluate (and of `pre`) giving the right
    operand.

  - pre:
    
    The values of the LAG / DIF calls of the right operand.

## Value

1 or 0.
