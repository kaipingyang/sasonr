# SAS `LOGPDF(distribution, quantile <, parameters>)`

Logarithm of the density. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - dist:
    
    Character name of the distribution, not case sensitive: 'NORMAL' (or
    'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM',
    'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.

  - x:
    
    Numeric value at which the function is evaluated (a count for
    discrete distributions). A missing value gives a missing result.

  - ...:
    
    Distribution parameters in the order SAS 9.4 defines: NORMAL
    location and scale (default 0, 1); T df \<, nc\>; CHISQ df \<, nc\>;
    F ndf, ddf \<, nc\>; BINOMIAL p, n; POISSON mean; UNIFORM left,
    right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b;
    GAMMA shape \<, scale\>; LOGNORMAL location, scale (default 0, 1).

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

Arguments and parameterisation are those of the SAS function (order of
arguments, noncentrality), not those of R's d/p/q/r functions.

## Character NA

A character `NA` counts as the blank value `" "`: sasonr has no
character missing value apart from blank, so `NA_character_` gives the
result of a blank argument, element by element. A numeric `NA` is the
numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is
the blank value in a character argument and the numeric missing value in
a numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## See also

Other probability functions: `sas_fn_cdf()`, `sas_fn_cinv()`,
`sas_fn_finv()`, `sas_fn_logcdf()`, `sas_fn_logsdf()`, `sas_fn_pdf()`,
`sas_fn_poisson()`, `sas_fn_probbnml()`, `sas_fn_probchi()`,
`sas_fn_probf()`, `sas_fn_probit()`, `sas_fn_probnorm()`,
`sas_fn_probt()`, `sas_fn_quantile()`, `sas_fn_sdf()`, `sas_fn_tinv()`

## Examples

``` r
# LOGPDF: each call is explained above it and followed by its result

# LOGPDF is approximate: in strict mode (the default) a direct call stops; these calls
# run with options(sasonr.strict = FALSE) and a warning of class sasonr_strict_warning.
old <- options(sasonr.strict = FALSE)

# The log of the standard normal density at 0 is -log(sqrt(2*pi)).
sas_fn_logpdf("NORMAL", 0) # logpdf('NORMAL', 0) = -0.918938533204673
#> Warning: sasonr: function LOGPDF is approximate
#> This warning is displayed once per session.
#> [1] -0.9189385

# Exponential distribution with scale 2: the density at 1 is exp(-1/2) / 2,
# whose log is -0.5 - log(2).
sas_fn_logpdf("EXPONENTIAL", 1, 2) # logpdf('EXPONENTIAL', 1, 2) = -1.19314718055995
#> [1] -1.193147

# A missing quantile gives a missing result.
sas_fn_logpdf("NORMAL", NA_real_) # logpdf('NORMAL', .) = .
#> [1] NA

options(old)
```
