# SAS `SECOND(time | datetime)`

Second. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric SAS time value (seconds since midnight) or datetime value
    (seconds since 1 January 1960); only the time of day is used. A
    missing value gives a missing result.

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
`sas_fn_month()`, `sas_fn_qtr()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# SECOND: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# SECOND extracts the seconds from a SAS time value.
sas_fn_second(37815) # second('10:30:15't) = 15
#> [1] 15

# Fractional seconds of a datetime value are kept: 15.5.
sas_fn_second(2026117815.5) # second('15MAR2024:10:30:15.5'dt) = 15.5
#> [1] 15.5

# Time 0 is midnight, second 0.
sas_fn_second(0) # second(0) = 0
#> [1] 0

# A missing argument gives a missing result.
sas_fn_second(NA_real_) # second(.) = .
#> [1] NA
```
