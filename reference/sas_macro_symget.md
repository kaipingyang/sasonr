# Read the value of a macro variable as text

In a script written by `sas_script()` for `sas_translate()`, a DATA step
whose double-quoted string holds a reference to a macro variable set by
`SELECT ... INTO :` in an earlier step builds the string when the step
runs: `paste0("Placebo (N=", sas_macro_symget("n1"), ")")` for `"Placebo
(N=&n1)"`.

## Usage

``` r
sas_macro_symget(name)
```

## Arguments

  - name:
    
    The name of the macro variable.

## Value

A string.

## Details

  - The value is read from the session of the running step, as the macro
    processor puts it into the string: with its leading and trailing
    blanks, without macro quoting.

  - A value with a double quotation mark or a macro reference or call in
    it stops with an "unsupported" error.

## Examples

``` r
s <- sas_session()
s |> sas_deferred(.sas_src = sas_src(1L, "%let n1 = 86;"))
s |>
  sas_data_step(
    "a",
    \(work) {
      work$a <- data.frame(label = paste0("Placebo (N=", sas_macro_symget("n1"), ")"))
    },
    .sas_src = sas_src(2L, "data a; label = \"Placebo (N=&n1)\"; run;", macro = TRUE)
  )
sas_work(s)$a$label
#> [1] "Placebo (N=86)"
# Placebo (N=86)
```
