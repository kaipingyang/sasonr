# Read one macro variable value from a session's symbol table

A plain function of its `session` argument (no active-session global or
closure): looks `name` up in the session's macro symbol table in the
same scope order as macro evaluation (innermost local frame, then outer
frames, then global symbols). Fails loud if the macro variable does not
exist.

## Usage

``` r
sas_macro_symval(session, name)
```

## Arguments

  - session:
    
    A session created by `sas_session()`.

  - name:
    
    One macro variable name.

## Value

The macro variable's value as a single character string.

## Examples

``` r
s <- sas_session()
s <- sas_macro_let(s, myvar = "42")
sas_macro_symval(s, "myvar")
#> [1] "42"
```
