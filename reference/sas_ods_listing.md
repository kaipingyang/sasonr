# The output of the LISTING destination

On a session, `sas_ods_listing()` gives what the LISTING destination
received so far (it is open by default; `sas_ods_close(s, "listing")`
closes it). On a result of `sas_run()` or of a procedure
(`sas_proc_means()`) it gives the listing of that result.

## Usage

``` r
sas_ods_listing(x, file = NULL)
```

## Arguments

  - x:
    
    A session (`sas_session()`), or a result of `sas_run()` or of a
    procedure.

  - file:
    
    `NULL`, or a path: the lines are written there.

## Value

The lines as a character vector (invisibly when `file` is given).

## Details

The lines are those the console shows: one blank line between pages, no
form feeds or FORMDLIM= lines (`res$listing` holds the lines of the
listing file).

## Examples

``` r
df <- data.frame(x = c(1, 2, 4))
res <- df |> sas_proc_means(var = x)
sas_ods_listing(res)
#>  [1] "The sasonr System"                                                
#>  [2] ""                                                                 
#>  [3] "The MEANS Procedure"                                              
#>  [4] ""                                                                 
#>  [5] "                      Analysis Variable : x"                      
#>  [6] ""                                                                 
#>  [7] "N            Mean         Std Dev         Minimum         Maximum"
#>  [8] "-----------------------------------------------------------------"
#>  [9] "3       2.3333333       1.5275252       1.0000000       4.0000000"
#> [10] "-----------------------------------------------------------------"
```
