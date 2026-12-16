# SAS `PROBF(x, ndf, ddf <, nc>)`

F cumulative probability. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric value at which the F CDF is evaluated. Missing gives
    missing.

  - n:
    
    Numerator degrees of freedom (SAS ndf), a positive number.

  - d:
    
    Denominator degrees of freedom (SAS ddf), a positive number.

  - nc:
    
    Optional noncentrality parameter, default 0 (central distribution);
    must be nonnegative.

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
`sas_fn_probbnml()`, `sas_fn_probchi()`, `sas_fn_probit()`,
`sas_fn_probnorm()`, `sas_fn_probt()`, `sas_fn_quantile()`,
`sas_fn_sdf()`, `sas_fn_tinv()`

## Examples

``` r
# PROBF: each call is explained above it and followed by its result

# PROBF is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# P(F <= 4) for an F distribution with 2 and 10 degrees of freedom.
sas_fn_probf(4, 2, 10) # probf(4, 2, 10) = 0.947077850598655
#> Warning: sasonr: function PROBF is approximate
#> This warning is displayed once per session.
#> [1] 0.9470779

# A missing argument gives a missing result.
sas_fn_probf(NA_real_, 1, 1) # probf(., 1, 1) = .
#> [1] NA

options(old)
```
