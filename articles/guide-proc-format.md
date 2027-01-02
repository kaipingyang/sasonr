# PROC FORMAT

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

PROC FORMAT defines user formats:

  - `VALUE` maps values or ranges to labels;
  - `INVALUE` maps text to values (an informat);
  - `PICTURE` writes numbers through a template of digit selectors.

PUT, INPUT, FORMAT statements and the procedures use these formats like
the built-in ones.

This guide shows PROC FORMAT three ways:

1.  as a SAS program run by `sas_run()`;
2.  as the R call `sas_proc_format()`, which returns a format catalog;
3.  with the catalog given to a procedure through `sas_settings()`.

## 1\. The SAS program

``` r
res <- sas_run(
  "
options nocenter;
proc format;
  value agegrp low -< 18 = 'Child'
               18 -< 65  = 'Adult'
               65 - high = 'Senior';
  value $sexf 'F' = 'Female' 'M' = 'Male';
run;
data pts;
  input id sex $ age;
  grp = put(age, agegrp.);
  format sex $sexf.;
  datalines;
1 F 12
2 M 40
3 F 71
;
run;
proc print data=pts noobs; run;
"
)
cat(sas_ods_listing(res), sep = "\n")
#> The sasonr System
#> 
#> id     sex      age     grp
#> 
#>  1    Female     12    Child
#>  2    Male       40    Adult
#>  3    Female     71    Senior
```

## 2\. The R call: a format catalog

`sas_proc_format()` takes each statement as an argument:

  - the argument name is the keyword: `value`, `invalue` or `picture`;
  - the argument value is the text of the statement after the keyword;
  - a keyword may be given several times, in the order of the step.

The result is a format catalog. Printing it lists the formats.

``` r
fmts <- sas_proc_format(
  value = "agegrp low -< 18 = 'Child' 18 -< 65 = 'Adult' 65 - high = 'Senior'",
  value = "$sexf 'F' = 'Female' 'M' = 'Male'"
)
fmts
#> <sasonr format catalog: 2 formats>
#>   AGEGRP  VALUE    numeric    3 ranges
#>   $SEXF   VALUE    character  2 ranges
```

Catalogs combine with `c()`. A format defined twice keeps its later
definition.

``` r
yn <- sas_proc_format(
  value = "yn 1 = 'Yes' 0 = 'No'",
  invalue = "ynin 'Y' = 1 'N' = 0"
)
all_fmts <- c(fmts, yn)
all_fmts
#> <sasonr format catalog: 4 formats>
#>   AGEGRP  VALUE    numeric    3 ranges
#>   $SEXF   VALUE    character  2 ranges
#>   YN      VALUE    numeric    2 ranges
#>   YNIN    INVALUE  numeric    2 ranges
```

### In a session

Inside `sas_proc_step()` the same call is a step of a session. The
formats go into the format catalog of the session, and the later steps
use them. This is the call that `sas_script()` writes for the PROC
FORMAT step above:

``` r
s <- sas_session()

s |>
  sas_proc_step(
    sas_proc_format(
      value = "agegrp low -< 18 = 'Child' 18 -< 65 = 'Adult' 65 - high = 'Senior'",
      value = "$sexf 'F' = 'Female' 'M' = 'Male'"
    )
  )

res <- sas_run(
  "data a; length g $ 6; g = put(40, agegrp.); run;",
  session = s
)
sas_work(s)$a
#> # A tibble: 1 × 1
#>   g    
#>   <chr>
#> 1 Adult
```

A short step on one line:

``` r
s |> sas_proc_step(sas_proc_format(value = "yn 1 = 'Yes' 0 = 'No'"))
```

## 3\. The catalog in a procedure

A procedure called on a data frame reads its formats from its settings.
Give the catalog as `sas_settings(formats = )`:

``` r
pts <- data.frame(
  id = 1:3,
  sex = c("F", "M", "F"),
  age = c(12, 40, 71)
)

pts |>
  sas_proc_print(
    options = sas_print_options(noobs = TRUE),
    format = c(sex = "$sexf.", age = "agegrp."),
    .settings = sas_settings(
      formats = all_fmts,
      center = FALSE
    )
  )
```

The same works for the other procedures, such as `sas_proc_freq()` and
`sas_proc_means()`.

The formats of a session join a catalog with `c()`. Start with a
catalog, so that `c()` makes a catalog. A session keeps its format
definitions in its `formats` environment, and `as.list()` gives them as
the named list that `c()` combines:

``` r
s_fmts <- c(
  sas_proc_format(),
  as.list(s$formats, all.names = TRUE, sorted = TRUE),
  fmts
)
s_fmts
#> <sasonr format catalog: 3 formats>
#>   YN      VALUE    numeric    2 ranges
#>   AGEGRP  VALUE    numeric    3 ranges
#>   $SEXF   VALUE    character  2 ranges
```

A statement text held in a variable is injected with `!!`:

``` r
txt <- "grade 1 = 'Mild' 2 = 'Moderate' 3 = 'Severe'"
sas_proc_format(value = !!txt)
#> <sasonr format catalog: 1 format>
#>   GRADE  VALUE    numeric    3 ranges
```

## Formats as factors and labelled vectors

A format catalog also works with R’s own tools for categories:

  - `sas_fmt_factor()` makes a factor of formatted values;
  - `sas_fmt_labelled()` makes value labels (the haven package).

### A factor in the order of a procedure

`sas_fmt_factor()` writes each value with the format, as `PUT()` does.
The formatted values become the levels of a factor. The levels come in
the order a procedure lists its class levels:

| Argument  | Meaning                                                                |
| --------- | ---------------------------------------------------------------------- |
| `proc`    | the procedure: `"freq"`, `"means"`, `"summary"` or `"tabulate"`        |
| `order`   | the `ORDER=` option: `"internal"`, `"formatted"`, `"data"` or `"freq"` |
| `missing` | `TRUE` keeps missing values as levels (the `MISSING` option)           |

``` r
sevf <- sas_proc_format(
  value = "sevf 1 = 'Mild' 2 = 'Moderate' 3 = 'Severe'"
)
sev <- c(2, 1, 3, 2, 1, 2, NA)

sas_fmt_factor(
  sev,
  fmt = "sevf.",
  proc = "freq",
  .settings = sas_settings(formats = sevf)
)
#> [1] Moderate Mild     Severe   Moderate Mild     Moderate <NA>    
#> Levels: Mild Moderate Severe
```

The default order is `"internal"`: the levels follow the values (1, 2,
3). The missing value is `NA` in the factor.

With `order = "freq"` the most frequent level comes first:

``` r
sas_fmt_factor(
  sev,
  fmt = "sevf.",
  order = "freq",
  proc = "freq",
  .settings = sas_settings(formats = sevf)
)
#> [1] Moderate Mild     Severe   Moderate Mild     Moderate <NA>    
#> Levels: Moderate Mild Severe
```

Ties under `order = "freq"` depend on the procedure:

  - PROC FREQ breaks them by the formatted value;
  - PROC TABULATE breaks them by the order of the data.

<!-- end list -->

``` r
trt <- c(1, 1, 2, 2, 3)
revf <- sas_proc_format(
  value = "revf 1 = 'Zulu' 2 = 'Mike' 3 = 'Alpha'"
)

sas_fmt_factor(
  trt,
  fmt = "revf.",
  order = "freq",
  proc = "freq",
  .settings = sas_settings(formats = revf)
)
#> [1] Zulu  Zulu  Mike  Mike  Alpha
#> Levels: Mike Zulu Alpha

sas_fmt_factor(
  trt,
  fmt = "revf.",
  order = "freq",
  proc = "tabulate",
  .settings = sas_settings(formats = revf)
)
#> [1] Zulu  Zulu  Mike  Mike  Alpha
#> Levels: Zulu Mike Alpha
```

The factor works with dplyr and ggplot2 like any factor. For example,
`dplyr::count()` lists the levels in the procedure’s order:

``` r
ae <- data.frame(sev = sev)
ae$sev_f <- sas_fmt_factor(
  ae$sev,
  fmt = "sevf.",
  order = "freq",
  proc = "freq",
  .settings = sas_settings(formats = sevf)
)
dplyr::count(ae, sev_f)
#>      sev_f n
#> 1 Moderate 3
#> 2     Mild 2
#> 3   Severe 1
#> 4     <NA> 1
```

### Value labels

`sas_fmt_labelled()` turns a VALUE format into value labels. The values
stay as they are; the format gives one label per value:

``` r
yn <- sas_proc_format(
  value = "yn 1 = 'Yes' 0 = 'No'"
)

answer <- sas_fmt_labelled(
  c(1, 0, 1),
  fmt = "yn.",
  .settings = sas_settings(formats = yn)
)
answer
#> <labelled<double>[3]>
#> [1] 1 0 1
#> 
#> Labels:
#>  value label
#>      0    No
#>      1   Yes
haven::as_factor(answer)
#> [1] Yes No  Yes
#> Levels: No Yes
```

Value labels hold single values only. These formats stop with a
`sasonr_unsupported` condition:

  - ranges such as `low -< 18` or `'A' - 'C'`;
  - `OTHER`;
  - a format nested in a label, such as `[yn.]`;
  - PICTURE formats;
  - labels for missing values, and special missing values in the data.

### What fails loud

Some level orders are not established. `sas_fmt_factor()` stops with a
`sasonr_unsupported` condition for them:

| Case                                                                                       | Procedures                       |
| ------------------------------------------------------------------------------------------ | -------------------------------- |
| `order = "formatted"`                                                                      | `"freq"`, `"means"`, `"summary"` |
| `order = "freq"` with two levels of the same count                                         | `"means"`, `"summary"`           |
| `order = "freq"`, numbers without a format, tied counts whose text and value orders differ | `"freq"`                         |
| `missing = TRUE` with missing values                                                       | `"means"`, `"summary"`           |

## PICTURE formats

  - Digit selector `9` writes a digit and keeps zeros.
  - Digit selector `0` writes a digit and drops leading zeros.
  - The selectors fill the template from the right.
  - Other characters are written as they are.
  - `PREFIX=` and `MULT=` are options of the picture.

<!-- end list -->

``` r
res <- sas_run(
  "
proc format;
  picture pct low - high = '009.9%';
  picture usd low - high = '00,000,009' (prefix = '$');
run;
data _null_;
  x = 12.34; put x pct.;
  y = 1234567; put y usd.;
run;
"
)
cat(grep("^[ 0-9$]", sas_log(res, echo = FALSE), value = TRUE), sep = "\n")
#>  12.3%
#> $1,234,567
```

## What fails loud

These parts of PROC FORMAT are not implemented. They stop with a
`sasonr_unsupported` condition, in a program and in `sas_proc_format()`:

| Part                                                       | Example                                  |
| ---------------------------------------------------------- | ---------------------------------------- |
| The FMTLIB listing                                         | `proc format fmtlib;`                    |
| A library other than WORK                                  | `library=mylib`                          |
| Formats from or to a data set                              | `cntlin=`, `cntlout=`                    |
| Format options other than `DEFAULT=`                       | `(multilabel)`, `(notsorted)`, `(min=4)` |
| Picture options other than `PREFIX=`, `MULT=` and `NOEDIT` | `(fill='*')`, `(round)`                  |

The SELECT and EXCLUDE statements are not arguments of
`sas_proc_format()`: the call fails with an error.

`sas_proc_format()` does not resolve macro references. A `&name` or
`%name` outside single quotes in a statement text stops with a
`sasonr_unsupported` condition; in single quotes it is text, as in a
program.
