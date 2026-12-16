# SAS `WEEK(<date <, descriptor>>)`

Week number of the year. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - x:
    
    Optional SAS date value; when omitted, today's date is used. Missing
    gives missing.

  - desc:
    
    Optional descriptor (first letter used): 'U' (default) weeks start
    on Sunday, days before the first Sunday are week 0; 'V' ISO 8601
    weeks starting on Monday, week 1 contains 4 January; 'W' weeks start
    on Monday, days before the first Monday are week 0.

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
`sas_fn_timepart()`, `sas_fn_today()`, `sas_fn_weekday()`,
`sas_fn_year()`, `sas_fn_yrdif()`

## Examples

``` r
# WEEK: each call is explained above it and followed by its result
# (SAS dates are day counts from 1960-01-01; datetimes and times are seconds)

# With the default descriptor 'u' weeks start on Sunday and days before the
# first Sunday are week 0: week 10.
sas_fn_week(23450) # week('15MAR2024'd) = 10
#> [1] 10

# Descriptor 'v' gives the ISO 8601 week (weeks start on Monday; week 1
# contains 4 January): week 11.
sas_fn_week(23450, "v") # week('15MAR2024'd, 'v') = 11
#> [1] 11

# Descriptor 'w' counts weeks starting on Monday, with days before the first
# Monday in week 0: week 11.
sas_fn_week(23450, "w") # week('15MAR2024'd, 'w') = 11
#> [1] 11

# Under ISO 8601 rules Sunday 1 January 2023 belongs to week 52 of the previous
# year.
sas_fn_week(23011, "v") # week('01JAN2023'd, 'v') = 52
#> [1] 52
```
