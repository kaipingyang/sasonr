# PROC DATASETS, PROC APPEND and PROC DELETE

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

These procedures manage the members of a library (WORK here). PROC
CONTENTS, which describes a data set, has its own page ([PROC
CONTENTS](https://kaipingyang.github.io/sasonr/articles/guide-proc-contents.md)).

``` r
prog <- "
options nocenter;
data adsl;
  length subj $ 6;
  input subj $ age;
  label age = 'Age (years)';
  format age 3.;
  datalines;
S01 34
S02 41
;
run;
data extra;
  length subj $ 6;
  input subj $ age;
  datalines;
S03 29
;
run;
"
```

## PROC APPEND

`BASE=` gets the observations of `DATA=`.

``` r
res <- sas_run(paste(prog, "proc append base=adsl data=extra; run;"))
res$work$adsl
#> # A tibble: 3 × 2
#>   subj    age
#>   <chr> <dbl>
#> 1 S01      34
#> 2 S02      41
#> 3 S03      29
```

### As an R call

`sas_proc_append()` takes `base` and `data` as data set names and
`force` as a switch. The translation of the step above is this call:

``` r
s <- sas_session()
invisible(sas_run(prog, session = s))

s |> sas_proc_append(base = "adsl", data = "extra")
sas_work(s)$adsl
#> # A tibble: 3 × 2
#>   subj    age
#>   <chr> <dbl>
#> 1 S01      34
#> 2 S02      41
#> 3 S03      29
```

## PROC DATASETS and PROC DELETE

`DELETE` removes members; the log lists what was deleted.

``` r
res <- sas_run(paste(
  prog,
  "proc datasets library=work nolist; delete extra; run; quit;"
))
names(res$work)
#> [1] "adsl"
res <- sas_run(paste(prog, "proc delete data=extra; run;"))
names(res$work)
#> [1] "adsl"
```

### As an R call

`sas_proc_datasets()` takes the options of the PROC DATASETS statement
and its statements as arguments, in the order of the step:

  - `delete` takes names;
  - the other statements take their text;
  - `run = TRUE` ends a RUN group (and the data set of `modify`).

For the step `proc datasets library=work nolist; modify adsl; rename age
= agey; run; quit;` the translation writes this call:

``` r
s <- sas_session()
invisible(sas_run(prog, session = s))

s |>
  sas_proc_datasets(
    library = "work",
    nolist = TRUE,
    modify = "adsl",
    rename = "age = agey"
  )
names(sas_work(s)$adsl)
#> [1] "subj" "agey"
```

Several statements in one call, with a RUN group:

``` r
s <- sas_session()
invisible(sas_run(prog, session = s))

s |>
  sas_proc_datasets(
    nolist = TRUE,
    modify = "adsl",
    label = "age = 'Age at entry'",
    run = TRUE,
    delete = extra
  )
names(sas_work(s))
#> [1] "adsl"
```

`sas_proc_delete()` takes one data set name or several (`data = c("a",
"b")`):

``` r
s <- sas_session()
invisible(sas_run(prog, session = s))
s |> sas_proc_delete(data = "extra")
names(sas_work(s))
#> [1] "adsl"
```
