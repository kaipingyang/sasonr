# Formats and informats

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

User formats defined by PROC FORMAT, and the helpers that apply them to
data frames, live on this site. The value-level PUT and INPUT functions
and their examples are in [Formats and
informats](https://kaipingyang.github.io/sasonr.functions/articles/family-formats.html)
on the sasonr.functions site. \#\# User formats

`sas_proc_format()` defines user formats. `sas_fmt_factor()` applies one
and orders the levels as a procedure would list them.

``` r
fmts <- sas_proc_format(
  value = "sevf 1 = 'Mild' 2 = 'Moderate' 3 = 'Severe'"
)
sev <- c(2, 1, 3, 2, 1, 2)
# levels by value, as PROC FREQ lists them by default
sas_fmt_factor(
  sev,
  fmt = "sevf.",
  proc = "freq",
  .settings = sas_settings(formats = fmts)
)
#> [1] Moderate Mild     Severe   Moderate Mild     Moderate
#> Levels: Mild Moderate Severe
# levels by descending count
sas_fmt_factor(
  sev,
  fmt = "sevf.",
  order = "freq",
  proc = "freq",
  .settings = sas_settings(formats = fmts)
)
#> [1] Moderate Mild     Severe   Moderate Mild     Moderate
#> Levels: Moderate Mild Severe
```

More on PROC FORMAT: [PROC
FORMAT](https://kaipingyang.github.io/sasonr/articles/guide-proc-format.md).
