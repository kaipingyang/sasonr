# EXIST runtime adapter

Ask the function layer for EXIST() and answer membership from the step's
WORK (or the SASHELP directory), preserving the library rules of the
core.

## Usage

``` r
sas_rt_exist(name, type = NULL, work = NULL, .at = NULL)
```

## Arguments

  - name, type:
    
    EXIST() arguments.

  - work:
    
    The step's WORK environment (or view).

  - .at:
    
    The source place.
