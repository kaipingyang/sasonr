# Sort a data set as PROC SORT does

`sas_proc_sort()` is the procedure form of PROC SORT. Called on a data
frame it returns the data frame sorted as PROC SORT sorts a data set: a
stable sort by the BY variables, missing values before every number,
character values in the SAS collating sequence.

## Usage

``` r
sas_proc_sort(data, ..., out = NULL)
```

## Arguments

  - data:
    
    A data frame. Inside `sas_proc_step()`: the input data set of the
    session (a name or `sas_dataset()`; without it the last data set
    created).

  - ...:
    
    The switches of the PROC SORT statement (`nodupkey`, `noduprecs`,
    `equals`, `noequals`, `force`, `tagsort`, `threads`, `nothreads`,
    `overwrite`, each `= TRUE`) and the statements: `by` (required; `by
    = c(usubjid, desc(age))` or the SAS text as strings) and `where`
    (`sas_expr()`).

  - out:
    
    Inside `sas_proc_step()`: the output data set (a name or
    `sas_dataset()`). A call on a data frame does not take it.

## Value

The sorted data frame (a tibble, trailing blanks of character values
removed). Inside `sas_proc_step()` the step runs in the session.

## Details

In a session the step is `sas_proc_step(s, sas_proc_sort(...))`
(`sas_proc_step()`): `data` and `out` then name data sets of the
session, and without `out` the step sorts `data` in place.

## Examples

``` r
df <- data.frame(id = c(2, NA, 1), x = 1:3)
# missing values sort first
sas_proc_sort(df, by = id)
#> # A tibble: 3 × 2
#>      id     x
#>   <dbl> <dbl>
#> 1    NA     2
#> 2     1     3
#> 3     2     1
sas_proc_sort(data.frame(g = c("a", "a", "b")), by = g, nodupkey = TRUE)
#> # A tibble: 2 × 1
#>   g    
#>   <chr>
#> 1 a    
#> 2 b    

# in a session
s <- sas_session(work = list(a = df))
s |> sas_proc_step(sas_proc_sort(data = "a", out = "b", by = desc(id)))
sas_work(s)$b
#> # A tibble: 3 × 2
#>      id     x
#>   <dbl> <dbl>
#> 1     2     1
#> 2     1     3
#> 3    NA     2
```
