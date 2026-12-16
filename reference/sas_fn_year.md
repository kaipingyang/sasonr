# SAS `YEAR(date)`

Year. See the [SAS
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
`sas_fn_day()`, `sas_fn_dhms()`, `sas_fn_hms()`, `sas_fn_hour()`,
`sas_fn_intck()`, `sas_fn_intnx()`, `sas_fn_juldate()`,
`sas_fn_juldate7()`, `sas_fn_mdy()`, `sas_fn_minute()`,
`sas_fn_month()`, `sas_fn_qtr()`, `sas_fn_second()`, `sas_fn_time()`,
`sas_fn_timepart()`, `sas_fn_today()`, `sas_fn_week()`,
`sas_fn_weekday()`, `sas_fn_yrdif()`

## Examples

``` r
# YEAR: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# YEAR returns the year of a SAS date value.
sas_fn_year(23450) # year('15MAR2024'd) = 2024
#> [1] 2024

# Date 0 is 1 January 1960.
sas_fn_year(0) # year(0) = 1960
#> [1] 1960

# Date -1 is 31 December 1959.
sas_fn_year(-1) # year(-1) = 1959
#> [1] 1959

# A missing argument gives a missing result.
sas_fn_year(NA_real_) # year(.) = .
#> [1] NA
```
