# IDE integration

``` r
library(sasonr)
#> Loading required package: sasonr.functions
```

A SAS client has windows around the program: a results window, the log,
a list of libraries, a table viewer. sasonr shows the same things in the
panes of the IDE that R runs in.

The IDE features only show things. A result, its data sets and its
values are the same in every IDE, in a terminal and in a knitr document.

## What each IDE offers

The features come one at a time. The table lists what each one needs to
work in each place where R runs.

| Feature                                           | RStudio              | Positron                             | VS Code              | Terminal                           | knitr                |
| ------------------------------------------------- | -------------------- | ------------------------------------ | -------------------- | ---------------------------------- | -------------------- |
| Results page (`sas_results()`)                    | Viewer               | Viewer                               | Viewer               | file only                          | no                   |
| Log in the console                                | yes                  | yes                                  | yes                  | yes                                | no                   |
| Log tab (`sas_log_tab()`)                         | editor tab           | editor tab                           | editor tab           | file only                          | file only            |
| ERROR and WARNING lines (`sas_markers()`)         | Markers pane         | links in the log                     | links in the log     | links, where the terminal has them | no                   |
| Libraries (`sas_connect()`)                       | Connections pane     | only with the older Connections pane | no                   | no                                 | no                   |
| Table viewer (`sas_view()`)                       | `View()` with labels | Data Explorer, labels on hover       | values only          | no                                 | no                   |
| Submit a SAS file or selection (addins)           | Addins menu          | command palette                      | command palette      | no                                 | no                   |
| Long programs in the background (`sas_run_job()`) | Background Jobs pane | background R process                 | background R process | background R process               | background R process |

“Viewer” needs R to run interactively and an IDE that has a viewer. In
VS Code that is the R extension.

No feature is used in a session that is not interactive (`Rscript`,
tests) or while knitr renders a document. The options of all features
are on the help page `?sasonr_ide`.

## Results page

The results page shows the procedure output of a session on one page. It
is the results window of a SAS client.

### The call

Make a session and run programs in it:

``` r
s <- sas_session()

prog <- "
data vitals;
  input arm $ pulse;
  datalines;
A 72
A 80
B 68
B 75
;
run;

proc means data=vitals n mean;
  var pulse;
run;
"

res <- sas_run(
  prog,
  session = s
)

res2 <- sas_run(
  "proc means data=vitals n max; class arm; var pulse; run;",
  session = s
)
```

In RStudio, Positron and VS Code the page opens in the Viewer by itself.
It is refreshed after each submission that writes procedure output.

To open the page again, for example after closing the Viewer:

``` r
sas_results(s)
```

`sas_results()` returns the path of the page. The page is a file in the
temporary directory of the R session.

A session keeps its output for the page in an interactive R session and
while knitr renders a document. In `Rscript` and in tests it keeps none.

### What appears

The page has two parts:

  - on the left, the **contents**: each submission, its procedure steps
    and their tables, each a link to its place on the page;
  - on the right, the **output** of each step, under a line that names
    the submission, the program line and the procedure.

The newest output is in view when the page opens. In a narrow Viewer the
contents move above the output.

This is the page of the session above:

In RStudio the page is in the Viewer pane, next to the Console:

![](figures/ide/rstudio-results-page.png)

The results page in the RStudio Viewer

Output that has no HTML view yet, such as PROC COMPARE, gets a one-line
note on the page. `sas_ods_listing()` gives its listing.

### The page and printing a result

Printing a result shows its HTML document in the Viewer (see
`?sasonr_print`). When the results page shows that output, the Viewer
shows the results page again, at that output. The console shows the log,
the listing and the data sets as usual.

![](figures/ide/rstudio-results-console.png)

Printing a result in the RStudio Console; the Viewer keeps the results
page

Without `session`, `sas_run()` has no results page. Printing its result
shows its own HTML document.

### Turning it off

The results page is on by default. To turn it off:

``` r
options(
  sasonr.results_page = FALSE
)
```

The environment variable `SASONR_RESULTS_PAGE=false` does the same.

With the page turned off, `sas_results(s)` still opens it.

`options(sasonr.ide = FALSE)` turns off every IDE feature. Then the
session keeps no output for the page, and `sas_results(s)` does not open
it.

| Setting               | Results page after each submission                                             |
| --------------------- | ------------------------------------------------------------------------------ |
| not set (the default) | on, where the IDE has a viewer                                                 |
| `TRUE`                | on; where the IDE has no viewer, an error stops each submission before it runs |
| `FALSE`               | off                                                                            |

The page never changes a run. If the Viewer fails, sasonr gives one
warning and the program runs on.

## The log window

The console shows the log of each result. A SAS client also has a log
window: the log of every submission to the session, in order. sasonr can
show that log in an editor tab.

### The call

``` r
sas_log_tab(s)
```

`sas_log_tab()` writes the log of the session to a `.log` file and opens
it in the editor, with the cursor on the last line. Call it again to
refresh the tab after more submissions.

The text is the log that printing a result shows in the console, without
colours. For the session above:

``` r
log_file <- sas_log_tab(s)
cat(readLines(log_file), sep = "\n")
#> 1          
#> 2          data vitals;
#> 3            input arm $ pulse;
#> 4            datalines;
#> 
#> NOTE: The data set WORK.VITALS has 4 observations and 2 variables.
#> 9          ;
#> 10         run;
#> 11         
#> 12         proc means data=vitals n mean;
#> 13           var pulse;
#> 14         run;
#> 
#> NOTE: There were 4 observations read from the data set WORK.VITALS.
#> NOTE: The PROCEDURE MEANS printed page 1.
#> 1          proc means data=vitals n max; class arm; var pulse; run;
#> 
#> NOTE: There were 4 observations read from the data set WORK.VITALS.
#> NOTE: The PROCEDURE MEANS printed page 2.
```

The file is in the temporary directory of the R session. It is deleted
when the session is closed.

### After each submission

The log tab is off by default, because the console already shows the
log. To open it after each submission:

``` r
options(
  sasonr.log_tab = TRUE
)
```

The environment variable `SASONR_LOG_TAB=true` does the same. Then the
file is rewritten after each submission to a session from
`sas_session()`, and the tab moves to its last line.

![](figures/ide/rstudio-log-tab.png)

The log tab in the RStudio editor after two submissions

| Setting               | Log tab after each submission                                                                 |
| --------------------- | --------------------------------------------------------------------------------------------- |
| not set (the default) | off; `sas_log_tab(s)` opens it                                                                |
| `TRUE`                | on; where the IDE cannot open a file at a line, an error stops each submission before it runs |
| `FALSE`               | off                                                                                           |

### Where it works

| Where R runs               | What you get                                                 |
| -------------------------- | ------------------------------------------------------------ |
| RStudio                    | an editor tab                                                |
| Positron                   | an editor tab; opening the log again reuses the tab          |
| VS Code                    | an editor tab (R extension)                                  |
| terminal, knitr, `Rscript` | no tab; `sas_log_tab()` writes the file and returns its path |

The tab never changes a run. If opening the file fails, sasonr gives one
warning and the program runs on.

## Errors and warnings

In a SAS client a click on an ERROR in the log opens the program at its
line. sasonr gives the same jump from the ERROR and WARNING lines of the
log.

### The call

`sas_markers()` takes a result or a session:

``` r
bad <- "
data vitals;
  input arm $ pulse;
  datalines;
A 72
B 68
;
run;

data high;
  set vitals;
  flag = pulse >;
run;
"

res3 <- sas_run(
  bad,
  on_error = "sas"
)

m <- sas_markers(res3)
m[, c("line", "type", "message")]
#>   line    type
#> 1   12   ERROR
#> 2   10 WARNING
#>                                                                                                                     message
#> 1                                                                                       ERROR: unexpected ';' in expression
#> 2 WARNING: The data set WORK.HIGH may be incomplete.  When this step was stopped there were 0 observations and 3 variables.
```

It returns one row per ERROR or WARNING message:

| Column    | What it holds                                     |
| --------- | ------------------------------------------------- |
| `file`    | the program file                                  |
| `line`    | the program line of the message                   |
| `column`  | the column, when the message gives one; else `NA` |
| `type`    | `"ERROR"` or `"WARNING"`                          |
| `message` | the text of the message                           |

A program given to `sas_run()` as a string has no file. sasonr writes a
copy of it to the temporary directory of the R session and points to the
copy. Its lines are numbered as in the log.

``` r
basename(m$file)
#> [1] "program-0723e78aab88.sas" "program-0723e78aab88.sas"
```

`sas_markers()` writes the copy also in `Rscript` and knitr, so the
`file` column always names a file that exists. Closing a session deletes
the copies of its programs.

Some messages point less exactly:

  - A file read with `%INCLUDE` is part of the program in the log. A
    message on one of its lines points into the temporary copy of the
    whole program, not into the included file.
  - A message on a line with a macro reference or call has that line and
    no column. The column would be one of the generated text.
  - A message whose place in the program is not known has no line
    (`NA`). It is in the table, but it gets no marker and no link.

### What appears

| Where R runs     | What you get                                                                                     |
| ---------------- | ------------------------------------------------------------------------------------------------ |
| RStudio          | the Markers pane, one marker per message; a click opens the program at the line                  |
| Positron         | the ERROR and WARNING lines of a printed result are links; a click opens the program at the line |
| VS Code          | the same links, where the terminal shows links                                                   |
| Terminal         | the same links, where the terminal shows links; else the plain log                               |
| knitr, `Rscript` | the table only                                                                                   |

In RStudio the markers appear by themselves after each submission that
has ERRORs or WARNINGs. A later submission without any clears them.

![](figures/ide/rstudio-markers.png)

The Markers pane in RStudio with a WARNING at line 1 and an ERROR at
line 12 of the program copy

A click on the ERROR marker opens the program at that line.

![](figures/ide/rstudio-markers-jump.png)

The program copy open in the RStudio editor at line 12, below it the
Markers pane with the ERROR selected

The links do not change the printed text. Only the first line of each
message becomes a link. Where the console has no links, the log prints
as before.

### Turning it off

The markers and the links are on by default. To turn them off:

``` r
options(
  sasonr.markers = FALSE,
  sasonr.hyperlinks = FALSE
)
```

| Setting                     | Effect                                                                                     |
| --------------------------- | ------------------------------------------------------------------------------------------ |
| `sasonr.markers` not set    | markers after each submission, where the IDE has a Markers pane                            |
| `sasonr.markers = TRUE`     | the same; where the IDE has no Markers pane, an error stops each submission before it runs |
| `sasonr.markers = FALSE`    | no markers by themselves; `sas_markers()` still shows them                                 |
| `sasonr.hyperlinks` not set | links where the console shows them and the Markers pane is not used                        |
| `sasonr.hyperlinks = TRUE`  | links also next to the Markers pane                                                        |
| `sasonr.hyperlinks = FALSE` | no links                                                                                   |

The environment variables `SASONR_MARKERS` and `SASONR_HYPERLINKS` do
the same. If a call to the Markers pane fails, sasonr gives one warning
and the program runs on.

## Libraries and data sets (Connections pane)

A SAS client lists the libraries of a session, the data sets in each
library and the variables of each data set. In RStudio, sasonr shows the
same list in the Connections pane.

### The call

In RStudio every session from `sas_session()` appears in the Connections
pane by itself. `sas_connect()` adds a session by hand, and
`sas_disconnect()` takes it out:

``` r
sas_connect(s)

sas_disconnect(s)
```

`sas_disconnect()` only takes the session out of the pane. The session
stays open and keeps its data sets. The disconnect button of the pane
does the same. `sas_session_close()` closes the session and takes it out
of the pane as well.

### What appears

The pane lists three levels:

| Level    | What it shows                                                                                       |
| -------- | --------------------------------------------------------------------------------------------------- |
| Library  | `WORK`; `SASHELP`, when a SASHELP directory is set; each libref that a `LIBNAME` statement assigned |
| Data set | the members of the library, in upper case                                                           |
| Variable | the name, then the type and length (`Char 6`, `Num 8`), the format and the label in quotes          |

For example, after this program:

``` r
sas_run(
  "
data trial;
  length arm $ 6;
  input id arm $ dose visit;
  label dose = 'Dose (mg)';
  format visit date9.;
  datalines;
1 A 10 22000
2 B 20 22001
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
#> 3            length arm $ 6;
#> 4            input id arm $ dose visit;
#> 5            label dose = 'Dose (mg)';
#> 6            format visit date9.;
#> 7            datalines;
#> 
#> NOTE: The data set WORK.TRIAL has 2 observations and 4 variables.
#> 10         ;
#> 11         run;
#> 
#> ── WORK data sets ──
#> 
#> WORK.TRIAL: 2 obs, 4 vars
#> WORK.VITALS: 4 obs, 2 vars
#> 
#> ── Translation ──
#> 
#> DATA step (line 2): L1 vectorised
```

the variables of `WORK.TRIAL` read:

| Variable | Type text           |
| -------- | ------------------- |
| `arm`    | `Char 6`            |
| `id`     | `Num 8`             |
| `dose`   | `Num 8 "Dose (mg)"` |
| `visit`  | `Num 8 DATE9.`      |

![](figures/ide/rstudio-connections.png)

The Connections pane in RStudio: the session expanded to WORK, the data
set TRIAL and its variables with type, length, format and label

The table icon next to a data set opens a preview. It shows the first
rows as `sas_view()` shows them (see [Viewing a data
set](#viewing-a-data-set)): each value is written with the format of its
variable.

![](figures/ide/rstudio-connections-preview.png)

The preview of WORK.TRIAL in RStudio

After each submission the pane is refreshed, so new WORK data sets
appear.

The pane only reads the session. Listing SASHELP reads the column
attributes of its members, not their data, and a preview reads only the
rows it shows.

Members of a `LIBNAME` library are read from their files. Where a file
does not give the length of a variable, the type shows without it
(`Char`, `Num`). A member of a transport file with several members has
no preview.

The pane does not keep the session alive. Remove the session (`rm(s)`),
and once R has collected it, it leaves the pane.

### Where it works

| Where R runs      | What you get                                                                                      |
| ----------------- | ------------------------------------------------------------------------------------------------- |
| RStudio           | the Connections pane                                                                              |
| Positron          | nothing by default; the default Data Connections pane does not show the connections of R packages |
| VS Code, terminal | nothing                                                                                           |
| knitr, `Rscript`  | nothing; `sas_connect()` does nothing                                                             |

In Positron the older Connections pane shows the session. Set the
Positron setting `dataConnections.enabled` to `false` and ask for the
feature:

``` r
options(
  sasonr.connections = TRUE
)
```

### Turning it off

| Setting                      | Effect                                                                                                                                                       |
| ---------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `sasonr.connections` not set | each new session in the pane, where the IDE has a Connections pane                                                                                           |
| `sasonr.connections = TRUE`  | the same; where the IDE has no Connections pane, an error stops each submission before it runs, and `sas_connect()`; `sas_session()` still makes the session |
| `sasonr.connections = FALSE` | no session in the pane by itself; `sas_connect()` still adds one                                                                                             |

The environment variable `SASONR_CONNECTIONS` does the same. If a call
to the Connections pane fails, sasonr gives one warning and the program
runs on.

## Viewing a data set

A SAS client opens a data set in a table viewer. The viewer writes each
value with the format of its variable and shows the variable labels.
`sas_view()` does the same with the data viewer of the IDE.

### The call

Give the session and the data set:

``` r
sas_view(s, "trial")
```

A member name alone is a WORK data set. `"libref.member"` names a data
set of another library, such as `"sashelp.class"`.

`sas_view()` also takes:

| First argument                                        | Example                    |
| ----------------------------------------------------- | -------------------------- |
| a session                                             | `sas_view(s, "trial")`     |
| the result of `sas_run()`                             | `sas_view(res, "trial")`   |
| the result of a procedure                             | `sas_view(means, "stats")` |
| a data frame with `label` and `format.sas` attributes | `sas_view(df)`             |

### What appears

The viewer gets a copy of the data set. The data set itself is not
changed. In the copy:

  - each variable is a column of text, named by the variable name;
  - a value of a variable with a format is the text that `PUT()` writes
    with that format;
  - a number without a format is written with the BEST12. format;
  - a number has no blanks around its text; a character value keeps its
    leading blanks and loses its trailing ones;
  - a missing number is `.`, a special missing value its letter, and a
    missing character value is blank;
  - each variable label is the `label` attribute of its column.

User formats come from the PROC FORMAT steps of the session, or of the
program for a `sas_run()` result. For a data frame, give them with
`.settings = sas_settings(formats = )`.

Because each column is text, the viewer sorts and filters by the text
you see: `10` comes before `9`. To sort by the values, view
`sas_work(s)$trial` instead.

Only the first 1000 observations are written. A larger data set gets a
message, and the viewer tab reads `WORK.TRIAL (first 1000 of 52000)`.
Set another number, or `Inf` for all of them:

``` r
options(sasonr.view_rows = 5000)
sas_view(s, "trial", n = Inf)
```

For the data set of the earlier example, with labels on two variables:

``` r
sas_run(
  "
data trial;
  set trial;
  label visit = 'Visit date';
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
#> 3            set trial;
#> 4            label visit = 'Visit date';
#> 5          run;
#> 
#> NOTE: There were 2 observations read from the data set WORK.TRIAL.
#> NOTE: The data set WORK.TRIAL has 2 observations and 4 variables.
#> 
#> ── WORK data sets ──
#> 
#> WORK.TRIAL: 2 obs, 4 vars
#> WORK.VITALS: 4 obs, 2 vars
#> 
#> ── Translation ──
#> 
#> DATA step (line 2): L1 vectorised
shown <- sas_view(s, "trial")
shown
#>   arm id dose     visit
#> 1   A  1   10 26MAR2020
#> 2   B  2   20 27MAR2020
attr(shown$visit, "label")
#> [1] "Visit date"
```

In RStudio the viewer tab is named `WORK.TRIAL`. The dates show as
`26MAR2020`, and each label shows under its column name:

![](figures/ide/rstudio-view.png)

The data viewer in RStudio: WORK.TRIAL with the visit dates in DATE9.
form and the labels under the column names

A format that sasonr does not support stops `sas_view()` with an error,
as it stops a program.

### Where it works

| Where R runs               | What you get                                                            |
| -------------------------- | ----------------------------------------------------------------------- |
| RStudio                    | the data viewer, with the labels under the column names                 |
| Positron                   | the Data Explorer; a label shows when the pointer is on its column name |
| VS Code                    | the data viewer, without the labels                                     |
| terminal, knitr, `Rscript` | no viewer; `sas_view()` returns the copy                                |

`options(sasonr.ide = FALSE)` also keeps the viewer closed: `sas_view()`
then only returns the copy. If the call to the viewer fails,
`sas_view()` gives a warning and returns the copy.

## Running SAS code from the editor

A SAS client submits the program in its editor, or the selected part of
it. Two RStudio addins do the same from the source editor of the IDE.

### The addins

| Addin                | What it submits                                                       |
| -------------------- | --------------------------------------------------------------------- |
| Submit SAS file      | the whole document in the editor                                      |
| Submit SAS selection | the selected text, or the line of the cursor when nothing is selected |

Open a `.sas` file, or a new document, and choose the addin from the
**Addins** menu of RStudio. A document that has a file is saved first. A
new document that was never saved is submitted as it is. A document
whose file is not a `.sas` file is not submitted.

To give an addin a keyboard shortcut, use **Tools \> Modify Keyboard
Shortcuts** and search for “Submit SAS”.

### The session

The addins run the code with `sas_run()` in a session kept in the global
variable `sasonr_session`. The first submission creates it with
`sas_session()` and says so. Later submissions run in the same session,
so the data sets, macro variables and formats of one submission are
there for the next.

The console can use the session too:

``` r
sas_work(sasonr_session)$trial
sas_view(sasonr_session, "trial")
```

A variable `sasonr_session` that holds something else is not replaced:
the addin stops with an error.

### What appears

The addin prints the result, as if you had typed `sas_run()` in the
console. The log and the listing appear in the console. The results
page, the Markers pane and the Connections pane are updated as for any
printed result.

The ERROR and WARNING lines point to a temporary copy of the submitted
code. For a whole document, its lines are the lines of the file.

In RStudio, after “Submit SAS file” on `vitals.sas`: the result in the
console, the session `sasonr_session` in the Environment pane, and the
Addins menu open on the two addins.

![](figures/ide/rstudio-addins.png)

The Addins menu of RStudio with Submit SAS file and Submit SAS
selection, the printed result in the console

### Data sets the program needs

A program often reads data that lives in R: a data frame of the global
environment, or a data set of a package such as `pharmaverseadam::adsl`.
Before the addins run a program in RStudio, they look for the WORK data
sets that it reads but that are not in WORK. The program does not create
them first, and the session does not have them yet.

When there are some, a dialog lists them. For each one, choose a source:

  - a data frame of the global environment,
  - a data set of a loaded package (and of pharmaverseadam and
    pharmaversesdtm when they are installed),
  - or any R expression, typed in the text field.

A data frame with the same name is chosen already. **Run** adds the data
frames to WORK and submits the program. **Cancel** submits nothing.

In RStudio, “Submit SAS file” on a table program that reads `WORK.ADSL`
and `WORK.ADAE`, with an empty WORK: the data sets of pharmaverseadam
with the same names are chosen already.

![](figures/ide/rstudio-work-dialog.png)

The dialog of the addin: WORK.ADSL and WORK.ADAE, each with the
pharmaverseadam data set of the same name chosen, and the
sas\_work\_add() call below

The dialog shows the R code of the change, and Run prints it in the
console. Copy it into a script to do the same without the dialog:

``` r
sas_work_add(sasonr_session, list(adsl = pharmaverseadam::adsl))
```

What is checked:

| Statement                  | Data sets read                     |
| -------------------------- | ---------------------------------- |
| SET, MERGE, UPDATE, MODIFY | the data sets of the list          |
| a procedure                | DATA=, BASE=, COMPARE=, CNTLIN=    |
| PROC SQL                   | FROM and JOIN, INSERT INTO, UPDATE |
| hash object                | DATASET:                           |

Names built with macro variables are not checked. After a macro call,
`%INCLUDE`, `CALL EXECUTE` or PROC DATASETS, the rest of the program is
not checked either: it may create the data sets itself.

Without the dialog (outside RStudio, or without the shiny and miniUI
packages) the program runs as it is. A missing data set then gives the
error `File WORK.ADSL.DATA does not exist.`, and the session of the
addins adds a NOTE after it with the `sas_work_add()` call.

### Managing WORK data

The addin **Manage WORK data** opens the same dialog for the data sets
in WORK. It shows the size of each one and the R expression it came
from. Each data set can be kept, replaced by another data frame or
removed, and new ones can be added. **Apply** makes the change and
prints its code.

After that program ran, the dialog lists the data sets in WORK:

![](figures/ide/rstudio-work-manage.png)

The Manage WORK data dialog: each WORK data set with its size, the R
expression it came from, and a choice to keep, replace or remove it

### Where it works

| Where R runs               | How to start an addin                               |
| -------------------------- | --------------------------------------------------- |
| RStudio                    | the Addins menu, or a keyboard shortcut             |
| Positron                   | the command “R: Launch RStudio Addin”               |
| VS Code                    | the command “R: Launch RStudio Addin” (R extension) |
| terminal, knitr, `Rscript` | no editor; the addins stop with an error            |

## Long programs in the background

A long program can run in another R process while you go on working in
the console. `sas_run_job()` takes the program file:

``` r
job <- sas_run_job("long_program.sas")
```

It returns at once and says where the result will be. When the program
has ended, read the result back:

``` r
res <- readRDS(job$result)
res
```

### Where the program runs

| Where R runs                | The program runs as                          | Its log                                                                  |
| --------------------------- | -------------------------------------------- | ------------------------------------------------------------------------ |
| RStudio                     | a background job in the Background Jobs pane | the job output: a line per step as it ends, then the log and the listing |
| Positron, VS Code, terminal | a background R process (the callr package)   | a text file next to the result                                           |

Print the job to see where it stands. Its status is `running`, `done`,
or `failed:` with the R error:

``` r
job
```

In a background R process, `job$process$is_alive()` tells whether the
program still runs.

The job of `trial.sas` in the Background Jobs pane of RStudio, at its
end: the log and the listing of the program.

![](figures/ide/rstudio-job.png)

The Background Jobs pane of RStudio: the job trial.sas has succeeded and
shows its log and listing

### What to know

  - The program runs in a session of its own. The data sets of your
    console session are not there; give data frames with `work =`.
  - The background process takes the library paths, the `sasonr.*`
    options and the `SASONR_*` environment variables of the console, so
    the result is the one `sas_run()` returns there. The options of the
    IDE features are left out: those features are off in the background.
  - The background process starts like a new R session and reads your
    `.Rprofile` first.
  - It loads the installed sasonr. When the console runs another copy
    (for example one loaded with `pkgload::load_all()`), `sas_run_job()`
    warns.
  - The files of a job are kept in the folder `jobs` of the user cache
    directory of sasonr (`tools::R_user_dir("sasonr", "cache")`). They
    stay after R ends; remove them when you no longer need them. Give
    `result = "prog.rds"` to put the result elsewhere.
  - A result or log file of an earlier run with the same name is removed
    when the job starts.
  - The result file is written only when the run ends without an R
    error. An ERROR in the log of the program is not an R error.
  - Without RStudio and without the callr package, `sas_run_job()` stops
    with an error.

`options(sasonr.jobs = FALSE)` uses a background R process in RStudio
too.
