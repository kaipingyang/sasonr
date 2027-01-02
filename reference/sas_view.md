# View a data set with its formats and labels

`sas_view()` opens a data set in the data viewer of the IDE, as a SAS
client opens it in its table viewer: each value is written with the
format of its variable, and the variable labels are the column labels.
The viewer gets a display copy; the data set itself is not changed.

## Usage

``` r
sas_view(
  x,
  member = NULL,
  n = getOption("sasonr.view_rows", 1000),
  .settings = NULL
)
```

## Arguments

  - x:
    
    A session from `sas_session()`, the result of `sas_run()`, the
    result of a procedure (its output data sets, `res@out`), or a data
    frame whose columns carry the attributes that `sas_work_add()` reads
    (`label`, `format.sas`).

  - member:
    
    The data set: `"trial"` (a WORK member) or `"libref.member"` for a
    session (WORK, SASHELP or a library of a LIBNAME statement). For a
    program or procedure result, the name of one of its data sets;
    `NULL` for the only one. Not used for a data frame.

  - n:
    
    The number of observations to write: a whole number or `Inf`.

  - .settings:
    
    The user formats: `sas_settings(formats = )`. `NULL` (the default)
    uses the format catalog of the session for a session, the formats of
    the program for a `sas_run()` result, and no user formats otherwise.

## Value

The display copy (a data frame), invisibly.

## Details

The display copy is a data frame of character columns, one per variable,
named by the variable names:

  - A value of a variable with a format is the text that `PUT()` with
    that format writes. User formats come from the format catalog of the
    session (PROC FORMAT steps), of the program for a `sas_run()`
    result, or from `.settings`.

  - A number without a format is written with the BEST12. format.

  - The text of a number has no leading or trailing blanks (numeric
    formats right-justify their text in the format width; the padding is
    removed). The text of a character value keeps its leading blanks, as
    `PUT()` writes them; its trailing blanks are removed.

  - A missing number is `.`; a special missing value is its letter (`A`,
    `_`), as `PUT()` writes it; a missing character value is blank.

  - A variable label is the `label` attribute of its column. RStudio
    shows it under the column name, Positron when the pointer is on the
    column name; VS Code does not show it.

Because every column is text, the viewer sorts and filters by the text
shown: `10` sorts before `9`, and `01FEB2020` before `01JAN2020`. Use
`sas_work()` (or `View()` of it) to sort by the values themselves.

Only the first `n` observations are written, 1000 unless
`options(sasonr.view_rows = )` says otherwise. When the data set has
more, `sas_view()` says so in a message, the title of the viewer reads
`WORK.TRIAL (first 1000 of 52000)`, and the returned copy holds those
rows only. `n = Inf` writes all of them, which takes time for large data
sets.

A format that sasonr does not support, or that strict mode does not
accept (see
[sasonr\_strict](https://kaipingyang.github.io/sasonr.functions/reference/sasonr_strict.html)),
stops with an error, as in a program.

In a session that is not interactive (`Rscript`, tests), while knitr
renders a document and with `options(sasonr.ide = FALSE)`, `sas_view()`
does not open the viewer and only returns the display copy. When the IDE
call fails, `sas_view()` gives a warning of class `sasonr_ide_warning`
and returns the display copy.

The viewer is the `View()` that R finds on the search path outside the
global environment (the one of RStudio or Positron, else
`utils::View()`). A `View()` that calls `sas_view()` again is not
followed: the viewer stays closed, with the same warning.

## See also

`sas_work()` for the values themselves,
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)
for the options.

## Examples

``` r
s <- sas_session()
sas_run(
  "
proc format;
  value $armf 'A' = 'Placebo' 'B' = 'Active';
run;
data trial;
  input id arm $ dose visit;
  label dose = 'Dose (mg)' visit = 'Visit date';
  format arm $armf. visit date9.;
  datalines;
1 A 10 22000
2 B . 22001
;
run;
",
  session = s
)
#> 
#> ── Log ──
#> 
#> No ERRORs or WARNINGs
#> 1          
#> 2          proc format;
#> 3            value $armf 'A' = 'Placebo' 'B' = 'Active';
#> NOTE: Format $ARMF has been output.
#> 4          run;
#> 
#> 5          data trial;
#> 6            input id arm $ dose visit;
#> 7            label dose = 'Dose (mg)' visit = 'Visit date';
#> 8            format arm $armf. visit date9.;
#> 9            datalines;
#> 
#> NOTE: The data set WORK.TRIAL has 2 observations and 4 variables.
#> 12         ;
#> 13         run;
#> 
#> ── WORK data sets ──
#> 
#> WORK.TRIAL: 2 obs, 4 vars
#> 
#> ── Translation ──
#> 
#> PROC FORMAT (line 2)
#> DATA step (line 5): L1 vectorised
shown <- sas_view(s, "trial")
shown
#>   id     arm dose     visit
#> 1  1 Placebo   10 26MAR2020
#> 2  2  Active    . 27MAR2020
attr(shown$dose, "label")
#> [1] "Dose (mg)"
sas_session_close(s)
```
