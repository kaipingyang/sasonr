# SAS `DHMS(date, hour, minute, second)`

Datetime from date, hour, minute and second. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - d:
    
    Numeric SAS date value (days since 1 January 1960; negative values
    are dates before 1960). A missing value gives a missing result.

  - h:
    
    Numeric hours; values above 23 carry over into later days. Missing
    gives missing.

  - m:
    
    Numeric minutes; values above 59 carry over. Missing gives missing.

  - s:
    
    Numeric seconds, fractions allowed. Missing gives missing.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

sasonr dates count days and sasonr datetimes count seconds from
1960-01-01; R's Date and POSIXct start at 1970-01-01.

## See also

Other datetime functions: `sas_fn_datdif()`, `sas_fn_date()`,
`sas_fn_datejul()`, `sas_fn_datepart()`, `sas_fn_datetime()`,
`sas_fn_day()`, `sas_fn_hms()`, `sas_fn_hour()`, `sas_fn_intck()`,
`sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# DHMS: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# DHMS builds a datetime value (seconds since 1960) from a date, hour, minute
# and second.
sas_fn_dhms(23450, 10, 30, 15) # dhms('15MAR2024'd, 10, 30, 15) = 2026117815
#> [1] 2026117815

# Hours beyond 23 carry over to the next day: 25 hours from date 0 is 90000
# seconds.
sas_fn_dhms(0, 25, 0, 0) # dhms(0, 25, 0, 0) = 90000
#> [1] 90000

# Fractional seconds are kept.
sas_fn_dhms(0, 0, 0, 0.5) # dhms(0, 0, 0, 0.5) = 0.5
#> [1] 0.5

# A missing argument gives a missing result.
sas_fn_dhms(NA_real_, 1, 1, 1) # dhms(., 1, 1, 1) = .
#> [1] NA
```
