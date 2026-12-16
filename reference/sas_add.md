# SAS arithmetic operators

`sas_add(x, y)`, `sas_sub()`, `sas_mul()`, `sas_div()` and `sas_pow()`
are the SAS operators `+`, `-`, `*`, `/` and `**`; `sas_neg(x)` is the
prefix minus `-x`. They differ from R's operators where sasonr values
differ:

## Usage

``` r
sas_add(x, y)

sas_sub(x, y)

sas_mul(x, y)

sas_div(x, y)

sas_pow(x, y)

sas_neg(x)
```

## Arguments

  - x, y:
    
    Numeric vectors; a value of length 1 is recycled. A logical vector
    counts as numeric (`NA` is the missing value).

## Value

A numeric vector.

## Details

  - A missing operand gives a missing result. A special missing value
    (`.A`) gives the ordinary missing value `.`.

  - Division by 0 gives a missing value and is a data error ("Division
    by zero detected").

  - `0 ** 0`, `0` to a negative power and a negative number to a
    non-integer power give a missing value and are data errors.

  - A result too large for a number (overflow) gives a missing value and
    is a data error ("A number has become too large").

A data error is a warning of class `sasonr_data_error` that carries the
text of the NOTE; inside a submission or a DATA step function it is
written to the log of the step instead.

## See also

Other SAS operators and values: `sas_as_char()`, `sas_concat()`,
`sas_cumsum()`, `sas_eq()`, `sas_first()`, `sas_fn_lag()`,
`sas_if_else()`, `sas_in()`, `sas_retain()`, `sas_true()`

## Examples

``` r
sas_add(c(1, NA), 2)
#> [1]  3 NA
# 3 NA
# a special missing value gives the ordinary missing value
sas_mul(sas_missing(".A"), 2)
#> [1] NA
# NA (.)
# division by 0: a missing value and a data error
tryCatch(sas_div(1, 0), sasonr_data_error = function(e) conditionMessage(e))
#> [1] "NOTE: Division by zero detected."
# "NOTE: Division by zero detected."
sas_pow(-8, 1 / 3) |> suppressWarnings()
#> [1] NA
# NA
sas_neg(c(2, NA))
#> [1] -2 NA
# -2 NA
```
