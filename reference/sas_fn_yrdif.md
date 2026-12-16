# SAS `YRDIF(sdate, edate <, basis>)`

Years between two dates under a day-count basis. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - start:
    
    Starting SAS date value (SAS sdate). Missing gives missing.

  - end:
    
    Ending SAS date value (SAS edate). Missing gives missing.

  - basis:
    
    Optional basis: 'AGE' (default) gives the age in completed years
    plus a fraction; 'ACT/ACT' divides actual days in each calendar year
    by 365 or 366; '30/360' uses 30-day months and 360-day years;
    'ACT/360' and 'ACT/365' divide actual days by 360 or 365.

  - .whole:
    
    `FALSE` (default) gives the value. `TRUE` gives, for 'AGE', a
    stand-in with the sign and the whole years of the age (plus 0.5 when
    there is a fraction): `FLOOR()`, `INT()` and `CEIL()` of it equal
    those of the age. Translated code passes it for `FLOOR(YRDIF(start,
    end, 'AGE'))`, the age in completed years.

## Value

A vector with one result per element (arguments are recycled), as the
SAS function returns per observation.

## Differences from R

sasonr dates count days and sasonr datetimes count seconds from
1960-01-01; R's Date and POSIXct start at 1970-01-01.

## Character NA

A character `NA` counts as the blank value `" "`: sasonr has no
character missing value apart from blank, so `NA_character_` gives the
result of a blank argument, element by element. A numeric `NA` is the
numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is
the blank value in a character argument and the numeric missing value in
a numeric one; in an argument that takes either type it gives the result
both readings agree on, and fails loud where they differ.

## See also

Other datetime functions: `sas_fn_datdif()`, `sas_fn_date()`,
`sas_fn_datejul()`, `sas_fn_datepart()`, `sas_fn_datetime()`,
`sas_fn_day()`, `sas_fn_dhms()`, `sas_fn_hms()`, `sas_fn_hour()`,
`sas_fn_intck()`, `sas_fn_intnx()`, `sas_fn_juldate()`,
`sas_fn_juldate7()`, `sas_fn_mdy()`, `sas_fn_minute()`,
`sas_fn_month()`, `sas_fn_qtr()`, `sas_fn_second()`, `sas_fn_time()`,
`sas_fn_timepart()`, `sas_fn_today()`, `sas_fn_week()`,
`sas_fn_weekday()`, `sas_fn_year()`

## Examples

``` r
# YRDIF: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# '30/360' counts 30-day months and 360-day years: 54 months are 4.5 years.
sas_fn_yrdif(21915, 23558, "30/360") # yrdif('01JAN2020'd, '01JUL2024'd, '30/360') = 4.5
#> [1] 4.5

# 'ACT/365' divides the actual number of days by 365.
sas_fn_yrdif(21915, 23558, "ACT/365") # yrdif('01JAN2020'd, '01JUL2024'd, 'ACT/365') = 4.5013698630137
#> [1] 4.50137
```
