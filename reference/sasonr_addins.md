# Submit SAS code from the editor

Two RStudio addins submit SAS code from the source editor, like the
submit commands of a SAS client:

## Usage

``` r
sasonr_addin_run_file()

sasonr_addin_run_selection()
```

## Value

The result of `sas_run()`, invisibly; `NULL` when there is no code to
submit.

## Details

  - **Submit SAS file** (`sasonr_addin_run_file()`) submits the whole
    document of the editor. A document that has a file is saved first; a
    new document that was never saved (or whose path is not a file on
    disk, such as `Untitled-1`) is submitted as it is. A document whose
    file name ends in something other than `.sas` is not submitted.

  - **Submit SAS selection** (`sasonr_addin_run_selection()`) submits
    the selected text, or the line of the cursor when nothing is
    selected.

Both run the code with `sas_run()` in the session held by the variable
`sasonr_session` of the global environment, and print the result. The
first submission creates that session with `sas_session()`. Later
submissions run in the same session, so the WORK data sets, macro
variables and formats of one submission are there for the next, and the
code typed in the console can use the session too:
`sas_view(sasonr_session, "trial")`. A variable `sasonr_session` that
holds something other than a session is not replaced: the addin stops
with an error.

Before the run, a program that reads WORK data sets that are not in WORK
opens a dialog to add data frames for them (see
[sasonr\_work\_dialog](https://kaipingyang.github.io/sasonr/reference/sasonr_work_dialog.md)).

Printing the result shows the log and the listing in the console and
updates the results page, the Markers pane and the Connections pane, the
same as a result printed from the console (see
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)).
The ERROR and WARNING lines point to the temporary copy of the submitted
code; for a whole document its lines are the lines of the file.

The addins are in the Addins menu of RStudio and can be given keyboard
shortcuts there (Tools \> Modify Keyboard Shortcuts). In VS Code and
Positron the command "R: Launch RStudio Addin" lists them. They need an
IDE with a source editor: elsewhere they stop with an error of class
`sasonr_ide_unavailable`.

## See also

`sas_run_job()` for long programs.
