# Options of the PROC REPORT statement

Builds the `options` argument of `sas_proc_report()`.

The procedure form of PROC REPORT: one report step on a data frame.

## Usage

``` r
sas_report_options(
  nowd = FALSE,
  headline = FALSE,
  headskip = FALSE,
  nocenter = FALSE,
  center = FALSE,
  missing = FALSE,
  noheader = FALSE,
  spacing = NULL,
  colwidth = NULL,
  split = NULL
)

sas_proc_report(data, ..., options = NULL, .settings = sas_settings())
```

## Arguments

  - nowd, headline, headskip, nocenter, center, missing, noheader:
    
    PROC REPORT statement flags.

  - spacing, colwidth:
    
    Integer spacing or column width.

  - split:
    
    The one-character split character.

  - data:
    
    A data frame.

  - ...:
    
    PROC REPORT statements (COLUMN, DEFINE, BREAK, RBREAK, COMPUTE,
    WHERE, FORMAT, LABEL).

  - options:
    
    A list from `sas_report_options()`, or `NULL`.

  - .settings:
    
    The settings of the step.

## Value

A `sasonr_proc_options` object.

A `sasonr_proc_result`.
