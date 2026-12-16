# SAS `PROBIT(p)`

Standard normal quantile. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - p:
    
    Numeric probability strictly between 0 and 1. A missing value gives
    a missing result.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Arguments and parameterisation are those of the SAS function (order of
arguments, noncentrality), not those of R's d/p/q/r functions.

## See also

Other probability functions: `sas_fn_cdf()`, `sas_fn_cinv()`,
`sas_fn_finv()`, `sas_fn_logcdf()`, `sas_fn_logpdf()`,
`sas_fn_logsdf()`, `sas_fn_pdf()`, `sas_fn_poisson()`,
`sas_fn_probbnml()`, `sas_fn_probchi()`, `sas_fn_probf()`,
`sas_fn_probnorm()`, `sas_fn_probt()`, `sas_fn_quantile()`,
`sas_fn_sdf()`, `sas_fn_tinv()`

## Examples

``` r
# PROBIT: each call is explained above it and followed by its result

# PROBIT is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# The probability 0.5 maps to 0.
sas_fn_probit(0.5) # probit(0.5) = 0
#> Warning: sasonr: function PROBIT is approximate
#> This warning is displayed once per session.
#> [1] 0

# A missing argument gives a missing result.
sas_fn_probit(NA_real_) # probit(.) = .
#> [1] NA

options(old)
```
