# SAS `HMS(hour, minute, second)`

Time value from hour, minute and second. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - h:
    
    Numeric hours. Missing gives missing.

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
`sas_fn_day()`, `sas_fn_dhms()`, `sas_fn_hour()`, `sas_fn_intck()`,
`sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# HMS: each call is explained above it and followed by its result

# HMS converts hours, minutes and seconds to a SAS time value in seconds:
# 10*3600 + 30*60 + 15.
sas_fn_hms(10, 30, 15) # hms(10, 30, 15) = 37815
#> [1] 37815

# Minutes may exceed 59: 90 minutes are 5400 seconds.
sas_fn_hms(0, 90, 0) # hms(0, 90, 0) = 5400
#> [1] 5400

# Fractional seconds are kept.
sas_fn_hms(1, 0, 0.25) # hms(1, 0, 0.25) = 3600.25
#> [1] 3600.25

# A missing argument gives a missing result.
sas_fn_hms(NA_real_, 1, 1) # hms(., 1, 1) = .
#> [1] NA
```
