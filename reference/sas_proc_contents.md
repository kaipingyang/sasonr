# PROC CONTENTS

The procedure form of PROC CONTENTS: the description of a data frame as
a SAS data set, without a session. The result is a value (a
`sasonr_proc_result`) that holds the listing (the data set attributes
and the variables with their type, length, format, informat and label)
and the OUT= data set; nothing is printed until the result is printed.

## Usage

``` r
sas_proc_contents(
  data,
  ...,
  out = NULL,
  options = NULL,
  .settings = sas_settings()
)
```

## Arguments

  - data:
    
    A data frame (the data set described).

  - ...:
    
    Not used: PROC CONTENTS has no statements.

  - out:
    
    The name of the OUT= data set (a string): one row per variable.

  - options:
    
    The options of the PROC statement: `sas_contents_options()`, or a
    list of them.

  - .settings:
    
    The settings the procedure reads (LINESIZE, the TITLE lines that
    head the listing, ...): `sas_settings()`.

## Value

A `sasonr_proc_result`, with the printing of the result of
`sas_proc_means()`. Its ODS tables are not available (`sas_ods_output()`
stops with an error): `res@out` gives the OUT= data set,
`sas_ods_listing()` the listing, `sas_log()` the messages; `res$call`
the call.

## Details

In a session the same call runs as a step inside `sas_proc_step()`:
there `data` names a data set of the session (`data = "adsl"`), and the
step writes the log, the listing and the OUT= data set of the session.
Inside `sas_proc_step()` the call is not run as written: the step gives
it the data set of the session, with the metadata of the session, and
the settings of the session.

The options of the PROC statement are one argument, `options`
(`sas_contents_options()` or a plain list); `data` and `out` are
arguments of their own. PROC CONTENTS has no statements.

A data frame is described as the data set `WORK.<name>`, `<name>` the
name of the variable it is given as (`DATA` when that is not a sasonr
name):

  - each column is a variable, in the order of the columns (the creation
    order); character columns have type `Char`, the others `Num` (Date,
    POSIXct and hms columns are converted, as for `sas_proc_means()`);

  - the length is the `sasonr.length` attribute of a column, else the
    longest value in bytes for a character column and 8 for a number;

  - the format and informat are the format attributes of haven, the
    label the `label` attribute;

  - the data set label is the `label` attribute of the data frame, the
    data set type its `sasonr.typemem` attribute;

  - Created and Last Modified are the time the procedure runs, when the
    data frame becomes a WORK data set; the engine, the encoding and the
    other data set attributes are those of a WORK data set.

A data frame that carries sort information (the `sasonr.sortedby`
attribute) fails loud, as in `sas_work_add()`: the sort information of a
data frame is not checked yet. In a session the sort information of a
sorted data set is shown.

## Examples

``` r
adsl <- data.frame(usubjid = c("S01", "S02"), age = c(34, 41))
attr(adsl$age, "label") <- "Age (years)"
res <- adsl |> sas_proc_contents(options = sas_contents_options(varnum = TRUE))
sas_ods_listing(res)
#>  [1] "The sasonr System"                                                                                     
#>  [2] ""                                                                                                      
#>  [3] "The CONTENTS Procedure"                                                                                
#>  [4] ""                                                                                                      
#>  [5] "Data Set Name        WORK.ADSL                                                Observations          2" 
#>  [6] "Member Type          DATA                                                     Variables             2" 
#>  [7] "Engine               V9                                                       Indexes               0" 
#>  [8] "Created              12/16/2026 20:22:12                                      Observation Length    16"
#>  [9] "Last Modified        12/16/2026 20:22:12                                      Deleted Observations  0" 
#> [10] "Protection                                                                    Compressed            NO"
#> [11] "Data Set Type                                                                 Sorted                NO"
#> [12] "Label                                                                                               "  
#> [13] "Data Representation  SOLARIS_X86_64, LINUX_X86_64, ALPHA_TRU64, LINUX_IA64"                            
#> [14] "Encoding             utf-8  Unicode (UTF-8)"                                                           
#> [15] ""                                                                                                      
#> [16] ""                                                                                                      
#> [17] "        Variables in Creation Order"                                                                   
#> [18] ""                                                                                                      
#> [19] "#    Variable    Type    Len    Label"                                                                 
#> [20] ""                                                                                                      
#> [21] "1    usubjid     Char      3"                                                                          
#> [22] "2    age         Num       8    Age (years)"                                                           
# the OUT= data set, without printed output
res <- adsl |>
  sas_proc_contents(
    out = "meta",
    options = sas_contents_options(noprint = TRUE)
  )
res@out$meta[, c("NAME", "TYPE", "LENGTH", "LABEL")]
#> # A tibble: 2 × 4
#>   NAME     TYPE LENGTH LABEL        
#>   <chr>   <dbl>  <dbl> <chr>        
#> 1 age         1      8 "Age (years)"
#> 2 usubjid     2      3 ""           
```
