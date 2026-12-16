# SAS `DAY(date)`

Day of the month. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Numeric SAS date value (days since 1 January 1960; negative values
    are dates before 1960). A missing value gives a missing result.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

sasonr dates count days and sasonr datetimes count seconds from
1960-01-01; R's Date and POSIXct start at 1970-01-01.

## See also

Other datetime functions: `sas_fn_datdif()`, `sas_fn_date()`,
`sas_fn_datejul()`, `sas_fn_datepart()`, `sas_fn_datetime()`,
`sas_fn_dhms()`, `sas_fn_hms()`, `sas_fn_hour()`, `sas_fn_intck()`,
`sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# DAY: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# DAY returns the day of the month of a SAS date value.
sas_fn_day(23450) # day('15MAR2024'd) = 15
#> [1] 15

# Date 0 is 1 January 1960, so the day is 1.
sas_fn_day(0) # day(0) = 1
#> [1] 1

# 29 February exists in the leap year 2024.
sas_fn_day(23435) # day('29FEB2024'd) = 29
#> [1] 29

# A missing argument gives a missing result.
sas_fn_day(NA_real_) # day(.) = .
#> [1] NA
```
