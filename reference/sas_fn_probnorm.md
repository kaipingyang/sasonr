# SAS `PROBNORM(x)`

Standard normal cumulative probability. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value at which the standard normal CDF is evaluated. Missing
    gives missing.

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
`sas_fn_probit()`, `sas_fn_probt()`, `sas_fn_quantile()`,
`sas_fn_sdf()`, `sas_fn_tinv()`

## Examples

``` r
# PROBNORM: each call is explained above it and followed by its result

# PROBNORM is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# The standard normal CDF at 1.96 is about 0.975.
sas_fn_probnorm(1.96) # probnorm(1.96) = 0.97500210485178
#> Warning: sasonr: function PROBNORM is approximate
#> This warning is displayed once per session.
#> [1] 0.9750021

# The standard normal CDF at 0 is 0.5.
sas_fn_probnorm(0) # probnorm(0) = 0.5
#> [1] 0.5

# A missing argument gives a missing result.
sas_fn_probnorm(NA_real_) # probnorm(.) = .
#> [1] NA

options(old)
```
