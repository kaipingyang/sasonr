# Strict mode: approximate and unsupported features fail loud

Every function, format and informat that sasonr implements has a status
in the feature registry, the files `functions.csv` and `formats.csv` in
`system.file("registry", package = "sasonr")`. The option
`sasonr.strict` decides what happens when a program uses a feature that
is not supported:

## Details

  - `TRUE` (the default): the program stops with a condition of class
    `sasonr_strict_error` (a subclass of `sasonr_unsupported`) that
    names the SAS feature, its status and the SAS line. This applies to
    `approximate` features (the last bits of numeric results may not be
    exact), `unsupported` ones, features missing from the registry, and
    functions called in a context (DATA step, WHERE, PROC SQL,
    `%SYSFUNC`) in which they are not supported.

  - `FALSE`: the program runs with the R implementation's values. In
    `sas_run()` the log gets one NOTE at the end of the submission that
    lists the approximate features used (event id `sasonr.approximate`
    in `$log_events`, also when the submission stops with an error), and
    each feature signals one warning of class `sasonr_strict_warning`
    per submission. A direct call of a function-layer function
    (`sas_fn_*()`) warns with class `sasonr_strict_warning` once per
    function and R session.

`supported` features, `partial` ones and clock-dependent
`not_comparable` functions (`TODAY()`, `DATE()`, `TIME()`, `DATETIME()`)
run in the contexts in which they are supported. Arguments outside the
domain in which a function's results are exact (for example very large
arguments of some date functions) are gated in the same way. Features
that are not implemented at all fail loud with `sasonr_unsupported` in
both modes.

The same rules apply to every call of a function of the function layer
(`sas_fn_*()`), whoever makes it: R code, a step written by hand for
`sas_data_step()`, or a translated program. The function is checked as
in a DATA step, `sas_fn_put()` and `sas_fn_input()` check their format
or informat (given as text such as `"8.2"`), and arguments outside the
exact input domain go through the strict gate. Where the DATA step
writes a data-error NOTE or sets `_ERROR_` (an invalid argument, invalid
data), the call returns the result a DATA step gives. Inside a session's
step the NOTE goes to the log of the step; a call from plain R signals a
warning of class `sasonr_data_error` that carries the NOTE text.

## Accepted numeric precision

The option `sasonr.precision` sets the accepted numeric precision of
results. Only `"E0"` (the default) is accepted: numeric results must be
the same double-precision value, and `approximate` features are gated as
described above.

The registries also list a precision level for each function, format and
PROC statistic (column `precision`): `"E0"` for exact results, `"E1"`,
`"E2"` or `"E3"` for an `approximate` feature whose relative error stays
within 1 unit in the last place (about 2.2e-16), 1e-15 or 1e-13, and an
empty value when no level is known. The levels are for information only.
Accepting the levels `"E1"` to `"E3"` is not available yet: an inexact
value could reach a key, a comparison, a rounding or a formatted value,
which must stay exact. Any other value than `"E0"` is an error.

The option is read once when `sas_run()` starts.

## Examples

``` r
# PROBT() is approximate: the last bits of some results may not be exact
try(sas_run("data a; y = probt(1.5, 10); run;"))
#> Error : function PROBT is approximate; set options(sasonr.strict = FALSE) to use it (SAS line 1)
res <- rlang::with_options(
  sasonr.strict = FALSE,
  suppressWarnings(sas_run("data a; y = probt(1.5, 10); run;"))
)
res$work$a$y
#> [1] 0.9177463
# the NOTE at the end of the log lists the approximate features
tail(res$log, 1)
#> [1] "NOTE: sasonr used approximate implementations: function PROBT."
```
