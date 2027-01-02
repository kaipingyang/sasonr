# The libraries of a session in the Connections pane

`sas_connect()` shows a session in the Connections pane of RStudio, like
the libraries window of a SAS client: the libraries of the session
(WORK, SASHELP and the librefs that LIBNAME statements assigned), the
data sets of each library and the variables of each data set with their
type and length (`Char 8`, `Num 8`), format and label. The preview of a
data set shows its first rows as `sas_view()` shows them: each value
written with the format of its variable. `sas_disconnect()` takes the
session out of the pane; the session itself stays open and keeps its
data sets.

## Usage

``` r
sas_connect(session)

sas_disconnect(session)
```

## Arguments

  - session:
    
    A session from `sas_session()`.

## Value

`TRUE` when the Connections pane was called, `FALSE` otherwise,
invisibly.

## Details

In an interactive R session in RStudio every session made with
`sas_session()` is shown in the pane by itself, and the pane is
refreshed at the end of each submission, so that new WORK data sets
appear. `sas_session_close()` takes the session out of the pane, and so
does removing the session (once R has collected it).
`options(sasonr.connections = FALSE)` turns that off (see
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md));
`sas_connect()` still shows the session. With
`options(sasonr.connections = TRUE)` in an R session without a
Connections pane, `sas_session()` makes the session as usual, and each
submission to it stops with an error before anything runs; so does
`sas_connect()`.

SASHELP is listed only when a SASHELP directory is set with
`options(sasonr.sashelp_dir)` or the environment variable
`SASONR_SASHELP_DIR`, and it lists the members that sasonr can read from
that directory. For a member stored as a `.sas7bdat` file, the variables
come from its column attribute file and the preview reads only the rows
it shows.

Members of a LIBNAME library are read from their files: the variables
from the file's header, the preview from its first rows. Where the file
does not give the length of a variable, the type shows without it
(`Char`, `Num`). A member of a transport file with several members has
no preview.

The pane only reads the session: its data sets, their metadata and the
results are not changed. In a session that is not interactive
(`Rscript`, tests) and while knitr renders a document, `sas_connect()`
and `sas_disconnect()` do nothing.

Positron does not show the connections of R packages in its default Data
Connections pane, and VS Code has no Connections pane; see
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md).

## See also

`sas_work()` and `sas_meta()` for the data sets and their metadata,
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)
for the options.

## Examples

``` r
s <- sas_session()
sas_run(
  "
data trial;
  input id arm $ dose;
  label dose = 'Dose (mg)';
  datalines;
1 A 10
2 B 20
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
#> 2          data trial;
#> 3            input id arm $ dose;
#> 4            label dose = 'Dose (mg)';
#> 5            datalines;
#> 
#> NOTE: The data set WORK.TRIAL has 2 observations and 3 variables.
#> 8          ;
#> 9          run;
#> 
#> ── WORK data sets ──
#> 
#> WORK.TRIAL: 2 obs, 3 vars
#> 
#> ── Translation ──
#> 
#> DATA step (line 2): L1 vectorised
sas_connect(s)
sas_disconnect(s)
sas_session_close(s)
```
