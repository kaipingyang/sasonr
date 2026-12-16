# SAS `TIMEPART(datetime)`

Time part of a datetime value. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric SAS datetime value (seconds since midnight, 1 January 1960).
    A missing value gives a missing result.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

sasonr dates count days and sasonr datetimes count seconds from
1960-01-01; R's Date and POSIXct start at 1970-01-01.

## See also

Other datetime functions: `sas_fn_datdif()`, `sas_fn_date()`,
`sas_fn_datejul()`, `sas_fn_datepart()`, `sas_fn_datetime()`,
`sas_fn_day()`, `sas_fn_dhms()`, `sas_fn_hms()`, `sas_fn_hour()`,
`sas_fn_intck()`, `sas_fn_intnx()`, `sas_fn_juldate()`,
`sas_fn_juldate7()`, `sas_fn_mdy()`, `sas_fn_minute()`,
`sas_fn_month()`, `sas_fn_qtr()`, `sas_fn_second()`, `sas_fn_time()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# TIMEPART: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# TIMEPART extracts the time of day in seconds from a datetime value: 10:30:15
# is 37815.
sas_fn_timepart(2026117815) # timepart('15MAR2024:10:30:15'dt) = 37815
#> [1] 37815

# One second before 1960 is 23:59:59 on the previous day, 86399 seconds.
sas_fn_timepart(-1) # timepart(-1) = 86399
#> [1] 86399

# Datetime 0 is midnight, time 0.
sas_fn_timepart(0) # timepart(0) = 0
#> [1] 0

# A missing argument gives a missing result.
sas_fn_timepart(NA_real_) # timepart(.) = .
#> [1] NA
```
