# ODS statements in a script

These verbs are the ODS global statements of a SAS program, called on a
session from `sas_session()`. `sas_script()` writes them for the ODS
statements of a program.

## Usage

``` r
sas_ods_open(
  session,
  destination = c("listing", "html", "rtf"),
  file = NULL,
  style = NULL,
  bodytitle = FALSE,
  .sas_src = NULL
)

sas_ods_close(
  session,
  destination = c("listing", "html", "rtf", "_all_"),
  .sas_src = NULL
)

sas_ods_output(session, ..., .sas_src = NULL)

sas_ods_proclabel(session, label, .sas_src = NULL)
```

## Arguments

  - session:
    
    A session from `sas_session()`.

  - destination:
    
    The destination: `"listing"`, `"html"` or `"rtf"`; `sas_ods_close()`
    also takes `"_all_"` (every open destination).

  - file:
    
    The file of the HTML or RTF destination (required for RTF).

  - style:
    
    The style of the HTML destination: `NULL` (the default style) or
    `"HTMLBlue"`.

  - bodytitle:
    
    For RTF: titles and footnotes in the body of the document instead of
    its page headers and footers (`BODYTITLE`).

  - .sas\_src:
    
    The SAS source of the statement, `sas_src()`: its program lines and
    text (optional; it gives the line numbers and the source echo of the
    log). It must be the same statement as the other arguments.

  - ...:
    
    `<table> = "<data set>"` pairs: an ODS table name or path and the
    WORK data set it is written to.

  - label:
    
    The procedure label.

## Value

The session, invisibly.

## Details

|                                          |                                                                |
| ---------------------------------------- | -------------------------------------------------------------- |
| SAS statement                            | verb                                                           |
| `ods listing;`                           | `sas_ods_open(s, "listing")`                                   |
| `ods html;`                              | `sas_ods_open(s, "html")`                                      |
| `ods html file='f.html' style=HTMLBlue;` | `sas_ods_open(s, "html", file = "f.html", style = "HTMLBlue")` |
| `ods rtf file='f.rtf' bodytitle;`        | `sas_ods_open(s, "rtf", file = "f.rtf", bodytitle = TRUE)`     |
| `ods html close;`                        | `sas_ods_close(s, "html")`                                     |
| `ods _all_ close;`                       | `sas_ods_close(s, "_all_")`                                    |
| `ods output Summary=m;`                  | `sas_ods_output(s, Summary = "m")`                             |
| `ods proclabel 'Demographics';`          | `sas_ods_proclabel(s, "Demographics")`                         |

A session starts with the LISTING destination open, as a batch program
does. An HTML or RTF file is written when its destination closes
(`sas_ods_close()` for it or for `"_all_"`, or the end of `sas_run()`).

`sas_ods_output()` asks the next procedure step to write ODS tables as
data sets: each argument names a table (`Summary`) or its path
(`Means.Summary`) and gives the data set (`"m"` or `"work.m"`). Table
names keep the spelling of SAS (`OneWayFreqs`) and match in any case, as
in SAS. The requests end with that step. A procedure result gives its
tables without a request: `res@ods`
([sasonr\_proc\_result](https://kaipingyang.github.io/sasonr/reference/sasonr_proc_result.md)).

`sas_ods_proclabel()` sets the label of the next procedure step in the
contents of `sas_results()`; the listing and the HTML and RTF files do
not change.

`ODS RESULTS ON`, `ODS RESULTS OFF` and `ODS NORESULTS` control the
links of the Results window of the SAS windowing environment and change
no output: a script has no call for them.

Options these verbs do not take, and destinations other than LISTING,
HTML and RTF, are not supported and raise an error of class
`sasonr_unsupported`.

## Examples

``` r
s <- sas_session(work = list(a = data.frame(x = c(2, 1, 3))))
f <- tempfile(fileext = ".html")
s |> sas_ods_open("html", file = f, style = "HTMLBlue")
s |> sas_ods_output(Summary = "m")
s |> sas_proc_step(sas_proc_means(data = "a", var = x))
s |> sas_ods_close("html")
file.exists(f)
#> [1] TRUE
# TRUE
names(sas_work(s)$m)
#> [1] "x_N"      "x_Mean"   "x_StdDev" "x_Min"    "x_Max"   
# the columns of the Summary table
```
