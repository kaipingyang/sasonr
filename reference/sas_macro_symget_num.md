# Read the value of a macro variable as numbers

In a script written by `sas_script()` for `sas_translate()`, a DATA step
that uses a macro variable set by `SELECT ... INTO :` in an earlier step
reads its value when the step runs. `sas_macro_symget_num()` gives the
numeric constants the value resolves to, as the step's SAS text reads
them in an ARRAY initial value list or an IN list.

## Usage

``` r
sas_macro_symget_num(name, n = NULL)
```

## Arguments

  - name:
    
    The name of the macro variable.

  - n:
    
    The number of constants the value must hold, or `NULL` for any
    number (an IN list).

## Value

A double vector.

## Details

  - The value is read from the session of the running step.

  - It must be a list of numeric constants, separated by blanks or
    commas, each with an optional sign. Anything else stops with an
    "unsupported" error: the translated step assumed numbers.

  - `n` is the number of constants the translated step assumed for the
    reference (one per element of an ARRAY initial value list); another
    number of constants stops with an "unsupported" error.

## Examples

``` r
s <- sas_session()
s |> sas_deferred(.sas_src = sas_src(1L, "%let bign = 86, 84;"))
s |>
  sas_data_step(
    "a",
    \(work) {
      work$a <- data.frame(x = sas_macro_symget_num("bign"))
    },
    .sas_src = sas_src(2L, "data a; do x = &bign; output; end; run;", macro = TRUE)
  )
sas_work(s)$a$x
#> [1] 86 84
# 86 84
```
