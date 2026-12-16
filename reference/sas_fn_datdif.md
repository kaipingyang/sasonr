# SAS `DATDIF(sdate, edate, basis)`

Days between two dates under a day-count basis. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - start:
    
    Starting SAS date value (SAS sdate). Missing gives missing.

  - end:
    
    Ending SAS date value (SAS edate); before `start` gives a negative
    result. Missing gives missing.

  - basis:
    
    Day-count basis: 'ACT/ACT' (or 'ACTUAL') counts actual days;
    '30/360' (or '360') counts 30-day months, treating the 31st as the
    30th. Default 'ACT/ACT'.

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

Other datetime functions: `sas_fn_date()`, `sas_fn_datejul()`,
`sas_fn_datepart()`, `sas_fn_datetime()`, `sas_fn_day()`,
`sas_fn_dhms()`, `sas_fn_hms()`, `sas_fn_hour()`, `sas_fn_intck()`,
`sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# DATDIF: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# With basis 'ACT/ACT' DATDIF counts actual days: 31 in January plus 29 in
# February 2024 = 60.
sas_fn_datdif(23376, 23436, "ACT/ACT") # datdif('01JAN2024'd, '01MAR2024'd, 'ACT/ACT') = 60
#> [1] 60

# Basis '30/360' treats every month as 30 days, so two months are 60 days.
sas_fn_datdif(23376, 23436, "30/360") # datdif('01JAN2024'd, '01MAR2024'd, '30/360') = 60
#> [1] 60

# Under '30/360' the 31st counts as the 30th, so 31 January to 1 March is 31
# days.
sas_fn_datdif(23406, 23436, "30/360") # datdif('31JAN2024'd, '01MAR2024'd, '30/360') = 31
#> [1] 31

# If the end date is before the start date, the result is negative.
sas_fn_datdif(23436, 23376, "ACT/ACT") # datdif('01MAR2024'd, '01JAN2024'd, 'ACT/ACT') = -60
#> [1] -60
```
