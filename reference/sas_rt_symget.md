# SYMGET runtime adapter

Resolve the macro symbol table and pass the values of the requested
names to `sas_fn_symget()`, which keeps the name rules and the result.

## Usage

``` r
sas_rt_symget(name, symtab, .at = NULL)
```

## Arguments

  - name:
    
    The macro variable name(s).

  - symtab:
    
    The macro symbol table (a macro session or the values).

  - .at:
    
    The source place.
