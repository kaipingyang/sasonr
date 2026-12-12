# Sort a data frame as PROC SORT does

The data-level form of PROC SORT (`sas_proc_sort()` runs it in a
session): a stable sort by the BY variables, missing values before every
number, character values in the SAS collating sequence.

## Usage

``` r
sas_sort_df(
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

## Examples

``` r
sas_sort_df(data.frame(id = c(2, NA, 1), x = 1:3), by = "id")
#> # A tibble: 3 × 2
#>      id     x
#>   <dbl> <int>
#> 1    NA     2
#> 2     1     3
#> 3     2     1
sas_sort_df(data.frame(g = c("a", "a", "b")), by = "g", nodupkey = TRUE)
#> # A tibble: 2 × 1
#>   g    
#>   <chr>
#> 1 a    
#> 2 b    
```
