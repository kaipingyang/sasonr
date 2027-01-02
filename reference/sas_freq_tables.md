# The TABLES statement of PROC FREQ

Builds the `tables` argument of `sas_proc_freq()`: the cross tabulation
with its `/` options, checked by the TABLES parser.

## Usage

``` r
sas_freq_tables(text)
```

## Arguments

  - text:
    
    The TABLES request: `"a*b / chisq nocum"`.

## Value

The statement as text (class `sas_stmt_text`), which `sas_proc_freq()`
reads.

## Examples

``` r
sas_freq_tables("arm * sex / chisq nocum")
#> <sas_stmt_text> arm * sex / chisq nocum
```
