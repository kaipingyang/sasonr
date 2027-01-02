# A PROC step in a session

Runs one PROC step in a session from the call of its procedure form: the
log, the listing, WORK and the macro variables of the session change as
with `sas_run()`. This is the call `sas_script()` writes for PROC MEANS,
SUMMARY, UNIVARIATE, FREQ, TABULATE, COMPARE, CONTENTS, TRANSPOSE, RANK,
PRINT, FORMAT and SQL steps; for all but SQL it is also the call
`sas_run()` itself runs. For PROC FORMAT the step adds the formats of
`sas_proc_format()` to the format catalog of the session. For PROC SQL
(`sas_proc_sql()`) the statements read and write the WORK library of the
session, `INTO :` sets macro variables of the session, and the log and
the reports go to the session.

## Usage

``` r
sas_proc_step(session, call, .sas_src = NULL, .expect_cols = NULL)
```

## Arguments

  - session:
    
    A session from `sas_session()`.

  - call:
    
    The call of a procedure form (`sas_proc_means(data = "adlb", ...)`).

  - .sas\_src:
    
    The SAS source of the step, `sas_src()`: the source echo and line
    numbers of the log. Without it the log echoes a SAS form of the call
    from line 1.

  - .expect\_cols:
    
    The variables the data set's declared inputs must have; a missing
    expected variable is an ERROR before the step runs.

## Value

The session, invisibly.

## Details

`call` is a call of a procedure form such as `sas_proc_means()`, written
as for a data frame except that `data` names a data set of the session
(`data = "adlb"`, `data = sas_dataset("adlb", where = sas_expr("aval
> 0"))`; without it the last data set created). The call is not run as
written. The step reads the data set (with its data set options and the
WHERE statement, writing the NOTE of the log), gives it to the procedure
with the labels, formats and lengths of the session on its columns,
together with the settings of the session (`sas_settings()`: LINESIZE,
the user formats, the TITLE lines, ...), and merges the result into the
session: the listing with titles and page numbers, the NOTEs and
WARNINGs of the log, the OUTPUT data sets with their attributes in WORK,
the automatic macro variables. Errors name the arguments of the inner
call.

Other procedures have their session verbs
([sas\_proc\_verbs](https://kaipingyang.github.io/sasonr/reference/sas_proc_verbs.md))
until they get their procedure forms.

## Examples

``` r
s <- sas_session(work = list(adlb = data.frame(arm = c("A", "A", "B"), aval = c(1, 2, 4))))
s |> sas_proc_step(sas_proc_means(data = "adlb", stats = c(n, mean), class = arm, var = aval))
cat(sas_ods_listing(s), sep = "\n")
#> The sasonr System
#> 
#> The MEANS Procedure
#> 
#>    Analysis Variable : aval
#> 
#>          N
#> arm    Obs    N            Mean
#> -------------------------------
#> A        2    2       1.5000000
#> 
#> B        1    1       4.0000000
#> -------------------------------
s |>
  sas_proc_step(sas_proc_summary(
    data = "adlb",
    options = sas_means_options(nway = TRUE),
    class = arm,
    var = aval,
    output = sas_means_output(out = "m", mean = m_aval)
  ))
sas_work(s)$m
#> # A tibble: 2 × 4
#>   arm   `_TYPE_` `_FREQ_` m_aval
#>   <chr>    <dbl>    <dbl>  <dbl>
#> 1 A            1        2    1.5
#> 2 B            1        1    4  
```
