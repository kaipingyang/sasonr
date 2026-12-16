# Add data frames to WORK from RStudio

Before **Submit SAS file** or **Submit SAS selection** runs a program in
RStudio, it looks for the WORK data sets that the program reads but
neither creates first nor finds in the WORK library of `sasonr_session`
(SET, MERGE, UPDATE, MODIFY, DATA= of a procedure, FROM and JOIN of PROC
SQL, DATASET: of a hash object). When there are some, a dialog lists
them. Each one gets a source: a data frame of the global environment, a
data set of a package (such as `pharmaverseadam::adsl`), or any R
expression typed in the text field. A data frame with the same name is
chosen already. **Run** adds the data frames with `sas_work_add()` and
submits the program; **Cancel** submits nothing.

## Usage

``` r
sasonr_addin_work()
```

## Value

`sasonr_addin_work()`: the session, invisibly; `NULL` when the dialog is
cancelled.

## Details

The dialog shows the equivalent `sas_work_add()` call, and Run prints it
in the console, so the call can be copied into a script.

Names built with macro variables or macro calls are not checked. After a
macro call, `%INCLUDE`, `CALL EXECUTE` or PROC DATASETS the rest of the
program is not checked either. Outside an interactive RStudio session,
or without the shiny and miniUI packages, there is no dialog and the
program runs as it is. Then a program that reads a missing data set gets
the error "File WORK.X.DATA does not exist." and, in the session of the
addins, a NOTE after it that shows the `sas_work_add()` call.

The addin **Manage WORK data** (`sasonr_addin_work()`) opens the dialog
with the data sets in WORK, their size and the R expression they came
from. Each one can be kept, replaced by another data frame or removed,
and new ones can be added.

## See also

[sasonr\_addins](https://kaipingyang.github.io/sasonr/reference/sasonr_addins.md),
`sas_work_add()`
