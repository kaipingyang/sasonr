# ODS destinations

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

The Output Delivery System (ODS) sends the tables of a procedure to
destinations. sasonr has one R function per destination, named
`sas_ods_<destination>()`.

| SAS                        | R                                                              |
| -------------------------- | -------------------------------------------------------------- |
| the LISTING destination    | `sas_ods_listing()`: the listing as text lines                 |
| `ODS HTML`                 | `sas_ods_html()`: the output as an HTML document               |
| `ODS OUTPUT`               | `res@ods`: the ODS tables of a procedure result as data frames |
| `ODS HTML FILE=… STYLE=…;` | `sas_ods_open(s, "html", file = …, style = …)`                 |
| `ODS HTML CLOSE;`          | `sas_ods_close(s, "html")`                                     |
| `ODS OUTPUT Summary=m;`    | `sas_ods_output(s, Summary = "m")`                             |
| `ODS PROCLABEL '…';`       | `sas_ods_proclabel(s, "…")`                                    |

`sas_ods_listing()` and `sas_ods_html()` take a session, a result of
`sas_run()` or a procedure result.

## The listing

``` r
df <- data.frame(x = c(1, 2, 4))
res <- df |> sas_proc_means(var = x)
# the listing of PROC MEANS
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

## ODS tables as data frames

`res@ods` gives the ODS tables of a procedure result, named as SAS names
them (`res@ods[["Summary"]]`). `res@out` gives the output data sets of
OUT= and the OUTPUT statement.

``` r
df <- data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))
res <- df |>
  sas_proc_means(
    class = arm,
    var = aval,
    output = sas_means_output(out = "m", mean = m)
  )
# the data set of the OUTPUT statement
res@out$m
#> # A tibble: 3 × 4
#>   arm   `_TYPE_` `_FREQ_`     m
#>   <chr>    <dbl>    <dbl> <dbl>
#> 1 ""           0        3  2.33
#> 2 "A"          1        2  1.5 
#> 3 "B"          1        1  4
# the ODS tables
names(res@ods)
#> [1] "Summary"
res@ods[["Summary"]]
#> # A tibble: 2 × 7
#>   arm    NObs aval_N aval_Mean aval_StdDev aval_Min aval_Max
#>   <chr> <dbl>  <dbl>     <dbl>       <dbl>    <dbl>    <dbl>
#> 1 A         2      2       1.5       0.707        1        2
#> 2 B         1      1       4        NA            4        4
```

## Destinations in a session

In a session, `sas_ods_open()` and `sas_ods_close()` open and close a
destination, as the ODS statements do.

``` r
s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
f <- tempfile(fileext = ".html")
s |> sas_ods_open("html", file = f, style = "HTMLBlue")
s |> sas_ods_output(Summary = "m")
s |> sas_proc_step(sas_proc_means(data = "a", var = x))
s |> sas_ods_close("html")
# the HTML file was written
file.exists(f)
#> [1] TRUE
# TRUE
# the Summary table is now the WORK data set M
names(sas_work(s)$m)
#> [1] "x_N"      "x_Mean"   "x_StdDev" "x_Min"    "x_Max"
```

The HTML and RTF documents are described in [Procedures: forms and
results](https://kaipingyang.github.io/sasonr/articles/procedures.html#the-html-document).
