# Register an ODS provider

The core package registers its table renderers and its PROC label lookup
when it is loaded. This is not a user interface.

## Usage

``` r
ods_register(kind, name, fn)
```

## Arguments

  - kind:
    
    The provider kind (`html_template` or `proc_label`).

  - name:
    
    The provider name.

  - fn:
    
    The provider function.

## Value

Invisibly, `fn`.
