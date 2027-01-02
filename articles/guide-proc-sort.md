# PROC SORT

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC SORT orders the observations of a data set. It writes no listing,
only the data set and the NOTEs of the log. PROC TRANSPOSE, which
reshapes a data set, has its own article.

``` r
prog <- "
data labs;
  input subj $ visit param $ aval;
  datalines;
S02 1 ALT 31
S01 2 ALT 28
S01 1 ALT 25
S02 2 ALT .
S01 1 AST 22
S02 1 AST 30
;
run;
"
```

## PROC SORT

`BY` sorts in ascending order; `DESCENDING` reverses the variable after
it. Missing values sort before every number. `OUT=` writes a new data
set and leaves the input as it is.

``` r
res <- sas_run(paste(
  prog,
  "
proc sort data=labs out=bysubj;
  by subj descending visit;
run;"
))
res$work$bysubj
#> # A tibble: 6 × 4
#>   subj  visit param  aval
#>   <chr> <dbl> <chr> <dbl>
#> 1 S01       2 ALT      28
#> 2 S01       1 ALT      25
#> 3 S01       1 AST      22
#> 4 S02       2 ALT      NA
#> 5 S02       1 ALT      31
#> 6 S02       1 AST      30
cat(sas_log(res), sep = "\n")
#> 1          
#> 2          data labs;
#> 3            input subj $ visit param $ aval;
#> 4            datalines;
#> 
#> NOTE: The data set WORK.LABS has 6 observations and 4 variables.
#> 11         ;
#> 12         run;
#> 13         
#> 14         proc sort data=labs out=bysubj;
#> 15           by subj descending visit;
#> 16         run;
#> 
#> NOTE: There were 6 observations read from the data set WORK.LABS.
#> NOTE: The data set WORK.BYSUBJ has 6 observations and 4 variables.
```

`NODUPKEY` keeps the first observation of each BY group and writes how
many it deleted.

``` r
res <- sas_run(paste(
  prog,
  "
proc sort data=labs out=first nodupkey;
  by subj;
run;"
))
res$work$first
#> # A tibble: 2 × 4
#>   subj  visit param  aval
#>   <chr> <dbl> <chr> <dbl>
#> 1 S01       2 ALT      28
#> 2 S02       1 ALT      31
```

### As an R call

The translation of a PROC SORT step is one call of `sas_proc_sort()` in
`sas_proc_step()`, and `sas_run()` runs that same call.

| SAS          | R argument | Example                     |
| ------------ | ---------- | --------------------------- |
| `DATA=`      | `data`     | `data = "labs"`             |
| `OUT=`       | `out`      | `out = "bysubj"`            |
| BY statement | `by`       | `by = c(subj, desc(visit))` |
| switches     | `TRUE`     | `nodupkey = TRUE`           |

  - `by` takes variable names, with `desc()` for a descending one.
  - `by` also takes the BY text as strings.

For the step `proc sort data=labs out=bysubj; by subj descending visit;
run;` the translation writes this call. Here it runs in a session of
your own:

``` r
s <- sas_session()
invisible(sas_run(prog, session = s))

s |> sas_proc_step(sas_proc_sort(data = "labs", out = "bysubj", by = c(subj, desc(visit))))
sas_work(s)$bysubj
#> # A tibble: 6 × 4
#>   subj  visit param  aval
#>   <chr> <dbl> <chr> <dbl>
#> 1 S01       2 ALT      28
#> 2 S01       1 ALT      25
#> 3 S01       1 AST      22
#> 4 S02       2 ALT      NA
#> 5 S02       1 ALT      31
#> 6 S02       1 AST      30
```

With NODUPKEY:

``` r
s |> sas_proc_step(sas_proc_sort(data = "labs", out = "first", nodupkey = TRUE, by = subj))
sas_work(s)$first
#> # A tibble: 2 × 4
#>   subj  visit param  aval
#>   <chr> <dbl> <chr> <dbl>
#> 1 S01       2 ALT      28
#> 2 S02       1 ALT      31
```

### On a data frame

`sas_proc_sort()` on a data frame sorts it the same way without a
session. It returns the sorted data frame.

``` r
df <- data.frame(subj = c("S02", "S01", "S01"), aval = c(31, NA, 25))
sas_proc_sort(df, by = c(subj, aval))
#> # A tibble: 3 × 2
#>   subj   aval
#>   <chr> <dbl>
#> 1 S01      NA
#> 2 S01      25
#> 3 S02      31
```
