# Using the panes of the IDE

sasonr can show what a SAS client shows in its windows in the panes of
the IDE that R runs in: a results page in the Viewer, the log in an
editor tab, the ERROR and WARNING lines in the Markers pane, the
session's libraries in the Connections pane, long programs as background
jobs, and links from the log to the lines of the program. These features
are added one at a time (see the NEWS); the options on this page are
already read, and each one takes effect when its feature is there.

## Details

The IDE features are for display only. A result object, its data sets
and its values are the same in every IDE, in a terminal and in a knitr
document.

## When a feature is used

A feature is used only when R runs interactively, knitr is not rendering
a document, and the IDE offers what the feature needs:

|                  |                       |                                       |                                                            |
| ---------------- | --------------------- | ------------------------------------- | ---------------------------------------------------------- |
| Feature          | Option                | Default                               | What the IDE must offer                                    |
| Results page     | `sasonr.results_page` | on                                    | a viewer (`getOption("viewer")`)                           |
| Log tab          | `sasonr.log_tab`      | off                                   | opening a file at a line (`rstudioapi::navigateToFile()`)  |
| Markers          | `sasonr.markers`      | on                                    | the Markers pane (`rstudioapi::sourceMarkers()`)           |
| Connections      | `sasonr.connections`  | on                                    | the Connections pane (`getOption("connectionObserver")`)   |
| Background jobs  | `sasonr.jobs`         | on                                    | background jobs (`rstudioapi::jobRunScript()`)             |
| Links in the log | `sasonr.hyperlinks`   | on where the Markers pane is not used | links in the console (`cli::ansi_has_hyperlink_support()`) |

Where the IDE does not offer a feature, sasonr leaves it out and prints
to the console as usual. In a session that is not interactive
(`Rscript`, tests) and while knitr renders a document, no feature is
used, whatever the options say.

Positron does not show the connections of R packages in its default Data
Connections pane. The Connections feature is therefore off in Positron
unless it is asked for with `options(sasonr.connections = TRUE)`, which
needs the older Connections pane (Positron setting
`dataConnections.enabled` set to `false`).

## Turning features on and off

Each setting is read from the option first, then from the environment
variable, then the default applies:

|                       |                       |
| --------------------- | --------------------- |
| Option                | Environment variable  |
| `sasonr.ide`          | `SASONR_IDE`          |
| `sasonr.results_page` | `SASONR_RESULTS_PAGE` |
| `sasonr.log_tab`      | `SASONR_LOG_TAB`      |
| `sasonr.markers`      | `SASONR_MARKERS`      |
| `sasonr.connections`  | `SASONR_CONNECTIONS`  |
| `sasonr.jobs`         | `SASONR_JOBS`         |
| `sasonr.hyperlinks`   | `SASONR_HYPERLINKS`   |

The values are:

  - `TRUE` (`"true"` in the environment variable): the feature is on.
    When the IDE does not offer it, using it stops with an error of
    class `sasonr_ide_unavailable`. For the results page that error
    comes when a submission starts, before any step runs.

  - `FALSE` (`"false"`): the feature is off.

  - `NULL` (an unset option), `"auto"` or an empty variable: the
    default. A feature that is on by default is used when the IDE offers
    it.

`options(sasonr.ide = FALSE)` or `SASONR_IDE=false` turns every feature
off.

A call to the IDE that fails does not stop the program: sasonr gives one
warning of class `sasonr_ide_warning` per feature and R session and goes
on without the feature. A setting that is not valid while a program runs
gives the same warning, and the program runs as without the feature.

## Examples

``` r
# no IDE features in this R session
old <- options(sasonr.ide = FALSE)
options(old)

# the log in an editor tab
old <- options(sasonr.log_tab = TRUE)
options(old)
```
