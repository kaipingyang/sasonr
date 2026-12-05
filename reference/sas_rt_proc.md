# Run a procedure of the PROC registry

Runs the procedure on the input data with the settings of the session (a
snapshot, `sas_settings()`). For a procedure with its procedure form the
step layer then merges the whole result into the session
(`proc_merge_session()`); for the others this merges the step
diagnostics (the messages, the ODS OUTPUT NOTEs, the macro variables)
and the translated code the rest: the data sets go to WORK through
`sas_rt_store()`, the listing and the tables to the session's
destinations.

## Usage

``` r
sas_rt_proc(name, df, spec, settings, inputs = NULL)
```

## Arguments

  - name:
    
    The procedure name as written (`"means"`, `"summary"`).

  - df:
    
    Input data (after WHERE).

  - spec:
    
    Specification built by the translator.

  - settings:
    
    The settings of the step (`.settings` in the translated code: the
    snapshot of the session when the step starts).

  - inputs:
    
    The further input data sets of the step, read by its code (`.in`:
    PROC COMPARE COMPARE=, PROC TABULATE CLASSDATA=), by role; `NULL`
    when it has none.

## Value

The result of the procedure (a `sasonr_proc_result`).
