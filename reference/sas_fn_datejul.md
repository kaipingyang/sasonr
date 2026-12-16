# SAS `DATEJUL(julian-date)`

SAS date from a Julian date (yyddd or yyyyddd). See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - j:
    
    Julian date as a number yyddd or yyyyddd (year followed by the
    3-digit day of the year); a 2-digit year is resolved with the
    YEARCUTOFF option. Missing gives missing.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

sasonr dates count days and sasonr datetimes count seconds from
1960-01-01; R's Date and POSIXct start at 1970-01-01.

## See also

Other datetime functions: `sas_fn_datdif()`, `sas_fn_date()`,
`sas_fn_datepart()`, `sas_fn_datetime()`, `sas_fn_day()`,
`sas_fn_dhms()`, `sas_fn_hms()`, `sas_fn_hour()`, `sas_fn_intck()`,
`sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# DATEJUL: each call is explained above it and followed by its result

# DATEJUL converts a Julian date yyyyddd (day 75 of 2024) to a SAS date value:
# 15 March 2024 is 23450.
sas_fn_datejul(2024075) # datejul(2024075) = 23450
#> [1] 23450

# Day 1 of 2024 is 1 January 2024, SAS date 23376.
sas_fn_datejul(2024001) # datejul(2024001) = 23376
#> [1] 23376

# 1 January 1960 is SAS date 0, the origin of SAS dates.
sas_fn_datejul(1960001) # datejul(1960001) = 0
#> [1] 0

# A missing argument gives a missing result.
sas_fn_datejul(NA_real_) # datejul(.) = .
#> [1] NA
```
