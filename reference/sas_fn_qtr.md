# SAS `QTR(date)`

Quarter of the year. See the [SAS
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
`sas_fn_month()`, `sas_fn_second()`, `sas_fn_time()`,
`sas_fn_timepart()`, `sas_fn_today()`, `sas_fn_week()`,
`sas_fn_weekday()`, `sas_fn_year()`, `sas_fn_yrdif()`

## Examples

``` r
# QTR: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# March is in quarter 1.
sas_fn_qtr(23450) # qtr('15MAR2024'd) = 1
#> [1] 1

# November is in quarter 4.
sas_fn_qtr(23695) # qtr('15NOV2024'd) = 4
#> [1] 4

# Date 0 (1 January 1960) is in quarter 1.
sas_fn_qtr(0) # qtr(0) = 1
#> [1] 1

# A missing argument gives a missing result.
sas_fn_qtr(NA_real_) # qtr(.) = .
#> [1] NA
```
