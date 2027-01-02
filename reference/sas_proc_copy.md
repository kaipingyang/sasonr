# PROC COPY from R arguments

`sas_proc_copy()` is the procedure form of PROC COPY: it returns the
plan that `sas_proc_step()` applies to a session. `inlib` and `outlib`
are library references (or `"work"`); `select` and `exclude` are member
names. `sas_copy_options()` builds the supported options (`memtype =
"data"`).

## Usage

``` r
sas_proc_copy(inlib, outlib, select = NULL, exclude = NULL, options = NULL)

sas_copy_options(memtype = NULL, ...)
```

## Arguments

  - inlib, outlib:
    
    The input and output library references.

  - select, exclude:
    
    Member names to copy or to leave out.

  - options:
    
    A list from `sas_copy_options()`, or `NULL`.

  - memtype:
    
    `NULL` (the default, ALL) or `"data"`.

  - ...:
    
    Unsupported PROC COPY options (fail loud).

## Value

A `sasonr_copy_plan` for `sas_proc_step()`.
