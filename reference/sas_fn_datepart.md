# SAS `DATEPART(datetime)`

Date part of a datetime value. See the [SAS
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
`sas_fn_datejul()`, `sas_fn_datetime()`, `sas_fn_day()`,
`sas_fn_dhms()`, `sas_fn_hms()`, `sas_fn_hour()`, `sas_fn_intck()`,
`sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# DATEPART: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# DATEPART extracts the date (days since 1960) from a datetime value (seconds
# since 1960).
sas_fn_datepart(2026117800) # datepart('15MAR2024:10:30:00'dt) = 23450
#> [1] 23450

# Datetime 0 is midnight on 1 January 1960, which is date 0.
sas_fn_datepart(0) # datepart(0) = 0
#> [1] 0

# One second before 1960 falls on 31 December 1959, date -1.
sas_fn_datepart(-1) # datepart(-1) = -1
#> [1] -1

# A missing argument gives a missing result.
sas_fn_datepart(NA_real_) # datepart(.) = .
#> [1] NA
```
