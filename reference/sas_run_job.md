# Run a long SAS program in the background

`sas_run_job()` runs a SAS program file with `sas_run()` in another R
process, so the console stays free while it runs. The result is saved to
an RDS file when the program ends; read it back with `readRDS()`.

## Usage

``` r
sas_run_job(file, ..., result = NULL, name = NULL)
```

## Arguments

  - file:
    
    The SAS program file (`.sas`).

  - ...:
    
    Arguments of `sas_run()`: `work`, `level`, `on_error`. A `session`
    cannot be given: the program runs in another R process.

  - result:
    
    The RDS file for the result. `NULL` (the default) is a new file
    named after the program in the `jobs` folder of the user cache
    directory (`<cache>/jobs/prog-<random>.rds`).

  - name:
    
    The name of the job; the default is the file name.

## Value

A `sasonr_job` object, invisibly: a list with `name`, `file`, `result`
(the RDS file), `status` (the status file), `log` (the log file of a
callr process, otherwise `NULL`), `backend` (`"rstudio"` or `"callr"`),
`id` (the RStudio job) and `process` (the callr process).

## Where the program runs

  - In RStudio it runs as a background job
    (`rstudioapi::jobRunScript()`). The Background Jobs pane lists it
    with its progress: a line per step as it ends, then the log and the
    listing.

  - Elsewhere (Positron, VS Code, a terminal, `Rscript`) it runs in a
    background R process of the callr package. The progress lines, the
    log and the listing go to a text file next to the result (`.log`
    instead of `.rds`). The process is in `job$process`:
    `job$process$is_alive()` tells whether it still runs.

Without RStudio's background jobs and without the callr package,
`sas_run_job()` stops with an error of class `sasonr_ide_unavailable`.
`options(sasonr.jobs = FALSE)` uses the callr process in RStudio too
(see
[sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)).

## The background R process

The process starts like a new R session: it reads the startup files
(`.Rprofile`) in both cases. Then it takes the settings of the console:

  - the library paths (`.libPaths()`);

  - every `sasonr.*` option (`sasonr.center`, `sasonr.on_error`,
    `sasonr.strict`, `sasonr.sashelp_dir`, ...) and every `SASONR_*`
    environment variable, except those of the IDE features (see
    [sasonr\_ide](https://kaipingyang.github.io/sasonr/reference/sasonr_ide.md)),
    which are off in the background process.

So the program gives the result that `sas_run()` gives in the console.
The program file is read as UTF-8 text, as the editor of the IDE reads
it.

The program runs in a session of its own, as `sas_run(code)` without a
session: the WORK data sets of the console session are not there; give
data frames with `work =`.

The process loads the installed sasonr, not a development copy loaded
with `pkgload::load_all()`. When the sasonr of the console is not the
installed one, `sas_run_job()` gives a warning of class
`sasonr_job_version`.

## The result

The result file is written when the run ends without an R error (an
ERROR in the log of the program is not an R error). A status file next
to it (`.status`) says `running`, `done`, or `failed:` with the R error;
the printed job shows it. A result or log file of an earlier run with
the same name is removed when the job starts.

Unless `result =` names another file, the files of a job are kept in the
user cache directory of sasonr, `tools::R_user_dir("sasonr", "cache")`,
in the folder `jobs`. They are kept after R ends (and after a restart of
R while a job runs); remove them when they are no longer needed.

## See also

`sas_run()`,
[sasonr\_addins](https://kaipingyang.github.io/sasonr/reference/sasonr_addins.md)
for submitting code from the editor.

## Examples

``` r
if (FALSE) { # \dontrun{
job <- sas_run_job("long_program.sas")
job
# ... later, when the job has ended
res <- readRDS(job$result)
res
} # }
```
