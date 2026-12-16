# SAS `JULDATE(date)`

Julian date (yyddd) of a SAS date. See the [SAS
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
`sas_fn_intck()`, `sas_fn_intnx()`, `sas_fn_juldate7()`, `sas_fn_mdy()`,
`sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`, `sas_fn_second()`,
`sas_fn_time()`, `sas_fn_timepart()`, `sas_fn_today()`, `sas_fn_week()`,
`sas_fn_weekday()`, `sas_fn_year()`, `sas_fn_yrdif()`

## Examples

``` r
# JULDATE: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# JULDATE gives the Julian date yyddd when the year lies within the YEARCUTOFF
# window: day 75 of 2024 is 24075.
sas_fn_juldate(23450) # juldate('15MAR2024'd) = 24075
#> [1] 24075

# 1 January 1960 (SAS date 0) is 60001: year 60, day 1.
sas_fn_juldate(0) # juldate('01JAN1960'd) = 60001
#> [1] 60001

# For a year outside the 100-year YEARCUTOFF window the 4-digit year is used:
# 1899365.
sas_fn_juldate(-21915) # juldate('31DEC1899'd) = 1899365
#> [1] 1899365

# A missing argument gives a missing result.
sas_fn_juldate(NA_real_) # juldate(.) = .
#> [1] NA
```
