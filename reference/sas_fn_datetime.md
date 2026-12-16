# SAS `DATETIME()`

Current datetime. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

sasonr dates count days and sasonr datetimes count seconds from
1960-01-01; R's Date and POSIXct start at 1970-01-01.

## See also

Other datetime functions: `sas_fn_datdif()`, `sas_fn_date()`,
`sas_fn_datejul()`, `sas_fn_datepart()`, `sas_fn_day()`,
`sas_fn_dhms()`, `sas_fn_hms()`, `sas_fn_hour()`, `sas_fn_intck()`,
`sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# DATETIME: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)
# DATETIME() returns the current date and time (the clock of the session), so
# its value changes over time; the examples check its type and range only.

# DATETIME() returns the current date and time in seconds since midnight, 1
# January 1960.
as.numeric(sas_fn_datetime() > 2019686400) # datetime() > '01JAN2024:00:00:00'dt = 1
#> [1] 1

# The date part of the current datetime equals today's date.
as.numeric(sas_fn_datepart(sas_fn_datetime()) == sas_fn_today()) # datepart(datetime()) = today() = 1
#> [1] 1
```
