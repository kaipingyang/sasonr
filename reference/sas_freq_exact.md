# The EXACT statement of PROC FREQ

Builds the `exact` argument of `sas_proc_freq()`: the exact tests to
request, given as names.

## Usage

``` r
sas_freq_exact(...)
```

## Arguments

  - ...:
    
    The tests: `fisher`, `binomial`, `relrisk`, `riskdiff`, `chisq`.

## Value

The statement as text (class `sas_stmt_text`).

## Examples

``` r
sas_freq_exact(fisher)
#> <sas_stmt_text> fisher
sas_freq_exact(fisher, chisq)
#> <sas_stmt_text> fisher chisq
```
