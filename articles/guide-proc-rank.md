# PROC RANK

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC RANK ranks the values of numeric variables. It prints nothing: its
product is the OUT= data set.

  - `VAR` chooses the variables to rank.
  - `RANKS` names new variables for the ranks. Without it, the ranks
    replace the values of the VAR variables.
  - `BY` ranks each group on its own.
  - Options of the PROC statement choose how tied values are ranked and
    what the rank becomes: a group number, a fraction or a percentage.

sasonr runs a PROC RANK step in three ways:

  - as part of a SAS program, with `sas_run()`;
  - as a step in a session from R, with `sas_proc_step()`;
  - as a procedure on a data frame, with `sas_proc_rank()`.

## Run a SAS program

The program below puts the subjects of each arm into two groups by their
change from baseline:

``` r
data_step <- "
data adlb;
  input arm $ subj $ chg;
  datalines;
A S01 4.5
A S02 -1
A S03 4.5
A S04 .
B S05 2
B S06 7.25
B S07 0
;
run;
"
res <- sas_run(paste0(
  data_step,
  "
proc rank data=adlb out=ranked groups=2;
  by arm;
  var chg;
  ranks chg_grp;
run;
"
))
res$work$ranked
#> # A tibble: 7 × 4
#>   arm   subj    chg chg_grp
#>   <chr> <chr> <dbl>   <dbl>
#> 1 A     S01    4.5        1
#> 2 A     S02   -1          0
#> 3 A     S03    4.5        1
#> 4 A     S04   NA         NA
#> 5 B     S05    2          1
#> 6 B     S06    7.25       1
#> 7 B     S07    0          0
```

The groups are numbered from 0. The missing value of S04 stays missing
and does not count.

The log shows the NOTEs of the step:

``` r
sas_log(res, echo = FALSE)
#> NOTE: The data set WORK.ADLB has 7 observations and 3 variables.
#> NOTE: There were 7 observations read from the data set WORK.ADLB.
#> NOTE: The data set WORK.RANKED has 7 observations and 4 variables.
```

## Run the step in a session

The translation of a program writes each PROC RANK step as one call of
`sas_proc_step()`, and `sas_run()` runs that same call. Inside it is the
call of the procedure, `sas_proc_rank()`. It is written as for a data
frame, except that `data` names a data set of the session.

The parts of the step map to arguments of `sas_proc_rank()`:

| SAS                                 | R argument | Example                                      |
| ----------------------------------- | ---------- | -------------------------------------------- |
| `DATA=`                             | `data`     | `data = "adlb"`                              |
| `OUT=`                              | `out`      | `out = "ranked"`                             |
| other options of the PROC statement | `options`  | `options = sas_rank_options(ties = "dense")` |
| VAR statement                       | `var`      | `var = chg`                                  |
| RANKS statement                     | `ranks`    | `ranks = chg_rank`                           |
| BY statement                        | `by`       | `by = arm`                                   |
| WHERE statement                     | `where`    | `where = sas_expr("chg > 0")`                |
| LABEL statement                     | `label`    | `label = c(chg_rank = "Rank of change")`     |

The options of the PROC statement are:

| SAS          | R                   | Meaning                                       |
| ------------ | ------------------- | --------------------------------------------- |
| `TIES=`      | `ties = "mean"`     | rank of tied values: mean, low, high or dense |
| `DESCENDING` | `descending = TRUE` | the largest value gets rank 1                 |
| `GROUPS=`    | `groups = 4`        | group numbers 0 to 3                          |
| `FRACTION`   | `fraction = TRUE`   | the rank divided by n                         |
| `PERCENT`    | `percent = TRUE`    | the fraction times 100                        |
| `NPLUS1`     | `nplus1 = TRUE`     | the rank divided by n + 1                     |
| `SAVAGE`     | `savage = TRUE`     | Savage (exponential) scores                   |

Here n is the number of nonmissing values (of distinct values with `ties
= "dense"`). `TIES=` is `"high"` by default with FRACTION, PERCENT and
NPLUS1, and `"mean"` otherwise. The Savage score of rank r is the sum of
1/j for j from n - r + 1 to n, minus 1; tied values get the mean of the
scores of their ranks. `options` also takes a plain list, such as
`list(ties = "low")`.

For the step of the program, the translation writes this call. Here it
runs in a session of your own, after the DATA step of the program:

``` r
s <- sas_session()
invisible(sas_run(data_step, session = s))

s |>
  sas_proc_step(
    sas_proc_rank(
      data = "adlb",
      out = "ranked",
      options = sas_rank_options(groups = 2),
      by = arm,
      var = chg,
      ranks = chg_grp
    )
  )

sas_work(s)$ranked
#> # A tibble: 7 × 4
#>   arm   subj    chg chg_grp
#>   <chr> <chr> <dbl>   <dbl>
#> 1 A     S01    4.5        1
#> 2 A     S02   -1          0
#> 3 A     S03    4.5        1
#> 4 A     S04   NA         NA
#> 5 B     S05    2          1
#> 6 B     S06    7.25       1
#> 7 B     S07    0          0
```

The step:

  - reads the data set from the session;
  - gives it to the procedure with the labels, formats and lengths of
    the session;
  - writes the log and the OUT= data set of the session.

Without RANKS, the ranks replace the values of the VAR variables. Their
label says so, and their format is dropped:

``` r
s |>
  sas_proc_step(
    sas_proc_rank(
      data = "adlb",
      out = "ranked",
      options = sas_rank_options(descending = TRUE, ties = "dense"),
      var = chg
    )
  )

sas_work(s)$ranked
#> # A tibble: 7 × 3
#>   arm   subj    chg
#>   <chr> <chr> <dbl>
#> 1 A     S01       2
#> 2 A     S02       5
#> 3 A     S03       2
#> 4 A     S04      NA
#> 5 B     S05       3
#> 6 B     S06       1
#> 7 B     S07       4
sas_meta(s)$ranked@labels
#> [[1]]
#> NULL
#> 
#> [[2]]
#> NULL
#> 
#> [[3]]
#> [1] "Values of chg Were Replaced by Ranks"
```

## Run the procedure on a data frame

Called on its own, `sas_proc_rank()` runs the step on a data frame,
without a session. It returns the result of the step as a value. The
step is built and computed as the step of a program.

``` r
scores <- data.frame(
  subj = c("S01", "S02", "S03", "S04", "S05"),
  score = c(12, 7, 12, 3, 9)
)

r <- scores |>
  sas_proc_rank(
    out = "ranked",
    options = sas_rank_options(percent = TRUE),
    var = score,
    ranks = pct
  )
r@out[[1]]
#> # A tibble: 5 × 3
#>   subj  score   pct
#>   <chr> <dbl> <dbl>
#> 1 S01      12   100
#> 2 S02       7    40
#> 3 S03      12   100
#> 4 S04       3    20
#> 5 S05       9    60
```

The new variable is labelled after the variable it ranks:

``` r
attr(r@out[[1]]$pct, "label")
#> [1] "Rank for Variable score"
```

### The parts of the result

  - `res@out`: the OUT= data set, with the label, format and length of
    each variable as column attributes;
  - `sas_log()`: the messages;
  - `r$call`: the call.

PROC RANK writes no ODS table and no listing. `as_tibble()` and
`res@ods` therefore have no table to give; `res@out` is the way to the
data.

## What fails loud

These stop with a `sasonr_unsupported` condition:

  - a step without OUT= (the DATAn name of the output data set);
  - NORMAL=, and the other options of the PROC statement not listed
    above;
  - more than one of GROUPS=, FRACTION, PERCENT, NPLUS1 and SAVAGE;
  - a character VAR variable;
  - a RANKS statement with another number of variables than VAR, or with
    the name of a variable of the input;
  - FORMAT and ATTRIB statements, and LABEL for a variable that is not
    in RANKS.

<!-- end list -->

``` r
tryCatch(
  scores |> sas_proc_rank(var = score),
  sasonr_unsupported = conditionMessage
)
#> [1] "Unsupported: PROC RANK without OUT= (DATAn naming) (SAS line 1)"
```
