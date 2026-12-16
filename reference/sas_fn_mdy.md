# SAS `MDY(month, day, year)`

SAS date from month, day and year. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - m:
    
    Month, an integer from 1 to 12.

  - d:
    
    Day of the month, an integer valid for the month and year.

  - y:
    
    Year with 2 or 4 digits; a 2-digit year is resolved with the
    YEARCUTOFF option. An invalid combination or a missing argument
    gives missing (with a note for invalid dates).

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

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
`sas_fn_juldate7()`, `sas_fn_minute()`, `sas_fn_month()`,
`sas_fn_qtr()`, `sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# MDY: each call is explained above it and followed by its result

# MDY builds a SAS date from month, day and year: 15 March 2024 is 23450.
sas_fn_mdy(3, 15, 2024) # mdy(3, 15, 2024) = 23450
#> [1] 23450

# 30 February is not a valid date, so the result is missing (with a note in the
# log).
sas_fn_mdy(2, 30, 2024) # mdy(2, 30, 2024) = .
#> Warning: NOTE: Invalid argument to function MDY(2,30,2024).
#> [1] NA

# 1 January 1960 is SAS date 0.
sas_fn_mdy(1, 1, 1960) # mdy(1, 1, 1960) = 0
#> [1] 0

# A missing argument gives a missing result.
sas_fn_mdy(NA_real_, 1, 2024) # mdy(., 1, 2024) = .
#> [1] NA
```
