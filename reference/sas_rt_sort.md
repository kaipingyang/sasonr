# Sort a data frame as PROC SORT does (run-time helper)

The sort of a translated PROC SORT step (`sas_proc_sort()` is the
procedure form): a stable sort by the BY variables, missing values
before every number, character values in the SAS collating sequence.

## Usage

``` r
sas_rt_sort(
  df,
  by,
  descending = rep(FALSE, length(by)),
  nodupkey = FALSE,
  noduprecs = FALSE,
  noequals = NULL
)
```

## Arguments

  - df:
    
    A data frame.

  - by:
    
    Names of the BY variables.

  - descending:
    
    One logical per BY variable: sort it in descending order.

  - nodupkey:
    
    Keep the first observation of each BY group.

  - noduprecs:
    
    Delete an observation identical to the one before.

  - noequals:
    
    `NULL` (the default: observations of equal BY values keep their
    order, as with the EQUALS option), or the record width in bytes of
    the data set (the NOEQUALS option): observations of equal BY values
    are then ordered as the sort leaves them.

## Value

The sorted data frame (a tibble).
