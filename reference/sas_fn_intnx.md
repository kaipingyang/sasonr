# SAS `INTNX(interval, start, increment <, alignment>)`

Date advanced by a number of intervals. See the [SAS
documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm)
(Functions and CALL Routines).

## Arguments

  - interval:
    
    Character interval name such as 'DAY', 'WEEK', 'MONTH', 'QTR',
    'YEAR', 'DTDAY', 'HOUR'; may include a multiplier and shift index
    (e.g. 'MONTH2.2').

  - start:
    
    Starting date, time or datetime value (must match the interval
    type).

  - n:
    
    Integer number of intervals to move; negative moves backwards, 0
    stays in the interval of `start`. Non-integers are truncated.

  - align:
    
    Optional alignment of the result within the interval: 'BEGINNING'
    ('B', default), 'MIDDLE' ('M'), 'END' ('E') or 'SAME' ('S', same
    position as `start`).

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
`sas_fn_intck()`, `sas_fn_juldate()`, `sas_fn_juldate7()`,
`sas_fn_mdy()`, `sas_fn_minute()`, `sas_fn_month()`, `sas_fn_qtr()`,
`sas_fn_second()`, `sas_fn_time()`, `sas_fn_timepart()`,
`sas_fn_today()`, `sas_fn_week()`, `sas_fn_weekday()`, `sas_fn_year()`,
`sas_fn_yrdif()`

## Examples

``` r
# INTNX: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# Advance 1 month: the beginning of the next month (alignment 'b' is the
# default).
sas_fn_intnx("month", 21929, 1) # intnx('month','15JAN2020'd,1) = 21946
#> [1] 21946

# Alignment 'e': the end of the next month.
sas_fn_intnx("month", 21929, 1, "e") # intnx('month','15JAN2020'd,1,'e') = 21974
#> [1] 21974

# Alignment 's': the same day in the next month.
sas_fn_intnx("month", 21929, 1, "s") # intnx('month','15JAN2020'd,1,'s') = 21960
#> [1] 21960

# Alignment 's' from 31 Jan: the same day does not exist in February, so the
# last day (29 Feb 2020).
sas_fn_intnx("month", 21945, 1, "s") # intnx('month','31JAN2020'd,1,'s') = 21974
#> [1] 21974

# A negative increment goes back: the beginning of the previous month.
sas_fn_intnx("month", 21929, -1) # intnx('month','15JAN2020'd,-1) = 21884
#> [1] 21884
```
