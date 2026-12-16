# SAS `INTCK(interval, start, end <, method>)`

Number of interval boundaries between two dates. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - interval:
    
    Character interval name such as 'DAY', 'WEEK', 'MONTH', 'QTR',
    'YEAR', 'DTDAY', 'HOUR'; may include a multiplier and shift index
    (e.g. 'MONTH2.2').

  - from:
    
    Starting date, time or datetime value (must match the interval
    type).

  - to:
    
    Ending date, time or datetime value.

  - method:
    
    Optional counting method: 'DISCRETE' (default, 'D') counts interval
    boundaries crossed; 'CONTINUOUS' ('C') counts complete intervals
    measured from `from`.

  - .at:
    
    Internal: source position `c(line, column)` used in log NOTEs.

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
`sas_fn_intnx()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# INTCK: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# Discrete method (default): one month boundary between 31 Jan and 1 Feb 2020.
sas_fn_intck("month", 21945, 21946) # intck('month','31JAN2020'd,'01FEB2020'd) = 1
#> [1] 1

# Continuous method 'c': less than a full month between 31 Jan and 1 Feb 2020,
# so 0.
sas_fn_intck("month", 21945, 21946, "c") # intck('month','31JAN2020'd,'01FEB2020'd,'c') = 0
#> [1] 0

# One year boundary between 31 Dec 2019 and 1 Jan 2020.
sas_fn_intck("year", 21914, 21915) # intck('year','31DEC2019'd,'01JAN2020'd) = 1
#> [1] 1

# A start after the end counts boundaries backwards: -2 months.
sas_fn_intck("month", 21975, 21915) # intck('month','01MAR2020'd,'01JAN2020'd) = -2
#> [1] -2
```
