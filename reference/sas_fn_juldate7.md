# SAS `JULDATE7(date)`

Seven-digit Julian date (yyyyddd). See the [SAS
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
`sas_fn_intck()`, `sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_mdy()`,
`sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`, `sas_fn_second()`,
`sas_fn_time()`, `sas_fn_timepart()`, `sas_fn_today()`, `sas_fn_week()`,
`sas_fn_weekday()`, `sas_fn_year()`, `sas_fn_yrdif()`

## Examples

``` r
# JULDATE7: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# JULDATE7 always returns a 7-digit Julian date yyyyddd: day 75 of 2024 is
# 2024075.
sas_fn_juldate7(23450) # juldate7('15MAR2024'd) = 2024075
#> [1] 2024075

# SAS date 0 (1 January 1960) is 1960001.
sas_fn_juldate7(0) # juldate7(0) = 1960001
#> [1] 1960001

# 31 December 1899 is day 365 of 1899.
sas_fn_juldate7(-21915) # juldate7('31DEC1899'd) = 1899365
#> [1] 1899365

# A missing argument gives a missing result.
sas_fn_juldate7(NA_real_) # juldate7(.) = .
#> [1] NA
```
