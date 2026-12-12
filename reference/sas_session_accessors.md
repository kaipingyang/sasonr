# Inspect a session

Functional accessors of a `sas_session()`: the WORK data sets (trailing
blanks of character values removed, as in `sas_run()` results; column
names in the case the program or the input data frame wrote them, such
as `Age` or `USUBJID`), their metadata, the macro variables and the
cumulative listing of all submissions (`sas_log()` gives the cumulative
log). `sas_session_close()` closes the PROC SQL connection.

## Usage

``` r
sas_work(session, trim = TRUE)

sas_session_add(session, work, attrs = c("error", "keep", "columns"))

sas_meta(session)

sas_macro_vars(session, scope = c("global", "automatic"))

sas_listing(session)

sas_session_close(session)
```

## Arguments

  - session:
    
    A session from `sas_session()`; for `sas_listing()` also the result
    of a procedure (`sas_proc_means()`: its listing, each page headed by
    the TITLE lines of its settings, without page numbers), of
    `sas_proc_sql()` (the reports of its SELECT statements) or of
    `sas_run()`.

  - trim:
    
    `TRUE` (trailing blanks of character values removed) or `FALSE` (the
    values as stored, padded to the variable length).

  - work:
    
    Named list of data frames to add to (or replace in) `WORK`.

  - attrs:
    
    When a data frame replaces a data set: `"error"` (columns without
    attributes fail when the variable of the same name had a format,
    informat, label or a length other than the default), `"keep"` (such
    columns keep the attributes of the old variable) or `"columns"` (the
    columns alone decide). Only variable attributes are kept: the data
    set label and the sort information come from the new data frame in
    every mode.

  - scope:
    
    `"global"` (user-defined global macro variables) or `"automatic"`
    (automatic macro variables such as `SYSCC`).

## Value

`sas_work()`: named list of tibbles. `sas_meta()`: named list of
variable metadata. `sas_macro_vars()`: named list of character values.
`sas_listing()`: character vector, the listing as printed in the
console: the pages one after the other, separated by one blank line
(`res$listing` holds the lines of the listing file, with the page breaks
of FORMDLIM=). `sas_session_add()`, `sas_session_close()`: the session,
invisibly.

## Details

Data frames added with `sas_session_add()` (or `sas_session(work = )`)
bring their column attributes: a `label`, and a format or informat as
haven writes them (`haven::read_sas()` gives both); a column without
them gets no label or format, its longest value as character length, and
length 8 for numbers. A column whose attributes R copied from another
column that is still in the data frame (`mutate(y = x * 2)`) loses them;
a column that is the only one carrying the attributes of a column that
is gone is taken as a rename (with a message); two or more such columns
are an error.

## Examples

``` r
s <- sas_session()
sas_run("%let study = X01; data a; x = 1; put x=; run;", session = s)
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 1          %let study = X01; data a; x = 1; put x=; run;
#> 
#> x=1
#> NOTE: The data set WORK.A has 1 observations and 1 variables.
#> 
#> ── WORK data sets ──
#> 
#> WORK.A: 1 obs, 1 vars
#> 
#> ── Translation ──
#> 
#> DATA step (line 1): L1 vectorised
names(sas_work(s))
#> [1] "a"
sas_macro_vars(s)
#> $study
#> [1] "X01"
#> 
sas_log(s)
#> 1          %let study = X01; data a; x = 1; put x=; run;
#> 
#> x=1
#> NOTE: The data set WORK.A has 1 observations and 1 variables.
sas_session_close(s)
```
