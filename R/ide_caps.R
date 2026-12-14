#' Using the panes of the IDE
#'
#' sasonr can show what a SAS client shows in its windows in the panes of the
#' IDE that R runs in: a results page in the Viewer, the log in an editor tab,
#' the ERROR and WARNING lines in the Markers pane, the session's libraries in
#' the Connections pane, long programs as background jobs, and links from the
#' log to the lines of the program. These features are added one at a time
#' (see the NEWS); the options on this page are already read, and each one
#' takes effect when its feature is there.
#'
#' The IDE features are for display only. A result object, its data sets and
#' its values are the same in every IDE, in a terminal and in a knitr document.
#'
#' @section When a feature is used:
#'
#' A feature is used only when R runs interactively, knitr is not rendering a
#' document, and the IDE offers what the feature needs:
#'
#' | Feature | Option | Default | What the IDE must offer |
#' |---|---|---|---|
#' | Results page | `sasonr.results_page` | on | a viewer (`getOption("viewer")`) |
#' | Log tab | `sasonr.log_tab` | off | opening a file at a line (`rstudioapi::navigateToFile()`) |
#' | Markers | `sasonr.markers` | on | the Markers pane (`rstudioapi::sourceMarkers()`) |
#' | Connections | `sasonr.connections` | on | the Connections pane (`getOption("connectionObserver")`) |
#' | Background jobs | `sasonr.jobs` | on | background jobs (`rstudioapi::jobRunScript()`) |
#' | Links in the log | `sasonr.hyperlinks` | on where the Markers pane is not used | links in the console (`cli::ansi_has_hyperlink_support()`) |
#'
#' Where the IDE does not offer a feature, sasonr leaves it out and prints to
#' the console as usual. In a session that is not interactive (`Rscript`,
#' tests) and while knitr renders a document, no feature is used, whatever
#' the options say.
#'
#' Positron does not show the connections of R packages in its default Data
#' Connections pane. The Connections feature is therefore off in Positron
#' unless it is asked for with `options(sasonr.connections = TRUE)`, which
#' needs the older Connections pane (Positron setting
#' `dataConnections.enabled` set to `false`).
#'
#' @section Turning features on and off:
#'
#' Each setting is read from the option first, then from the environment
#' variable, then the default applies:
#'
#' | Option | Environment variable |
#' |---|---|
#' | `sasonr.ide` | `SASONR_IDE` |
#' | `sasonr.results_page` | `SASONR_RESULTS_PAGE` |
#' | `sasonr.log_tab` | `SASONR_LOG_TAB` |
#' | `sasonr.markers` | `SASONR_MARKERS` |
#' | `sasonr.connections` | `SASONR_CONNECTIONS` |
#' | `sasonr.jobs` | `SASONR_JOBS` |
#' | `sasonr.hyperlinks` | `SASONR_HYPERLINKS` |
#'
#' The values are:
#'
#' * `TRUE` (`"true"` in the environment variable): the feature is on. When
#'   the IDE does not offer it, using it stops with an error of class
#'   `sasonr_ide_unavailable`. For the results page that error comes when a
#'   submission starts, before any step runs.
#' * `FALSE` (`"false"`): the feature is off.
#' * `NULL` (an unset option), `"auto"` or an empty variable: the default.
#'   A feature that is on by default is used when the IDE offers it.
#'
#' `options(sasonr.ide = FALSE)` or `SASONR_IDE=false` turns every feature
#' off.
#'
#' A call to the IDE that fails does not stop the program: sasonr gives one
#' warning of class `sasonr_ide_warning` per feature and R session and goes
#' on without the feature. A setting that is not valid while a program runs
#' gives the same warning, and the program runs as without the feature.
#'
#' @name sasonr_ide
#' @aliases sasonr.ide sasonr.results_page sasonr.log_tab sasonr.markers sasonr.connections sasonr.jobs sasonr.hyperlinks
#' @examples
#' # no IDE features in this R session
#' old <- options(sasonr.ide = FALSE)
#' options(old)
#'
#' # the log in an editor tab
#' old <- options(sasonr.log_tab = TRUE)
#' options(old)
NULL

# Internal capability layer (spec 13, step 1).  Every IDE feature asks
# ide_feature_on() whether to run and makes its IDE calls through ide_call().
# Capabilities are probed, never inferred from the name of the IDE: `ide` is
# information for messages only.  The one exception:
# Positron's default Data Connections pane does not show connectionObserver
# connections, so `connections` is FALSE there (ide_observer_shows()).

# Per-session state: positive results of the slow probes, the features
# that have already warned, and per session of sasonr (by its id) the state
# of its results page (`pages`, ide_results.R; dropped when the session is
# closed).
ide_env <- new.env(parent = emptyenv())
ide_env$cache <- list()
ide_env$warned <- character()
ide_env$pages <- new.env(parent = emptyenv())
# The temporary program copies (ide_diagnostics.R), by the hash of their
# lines, and whether the Markers pane shows markers of sasonr.
ide_env$programs <- list()
ide_env$markers_shown <- FALSE
# The background processes of sas_run_job() (ide_jobs.R): a callr process
# whose object is collected is killed, so they are kept here.
ide_env$jobs <- list()
# The sessions whose submission opens the log tab at its end (ide_logtab.R).
ide_env$logtabs <- list()

# The features: the capability each needs, the capability an explicit TRUE
# accepts (`forced`, for Positron's legacy Connections pane) and the default
# setting (NA = auto).
ide_features <- list(
  results_page = list(cap = "viewer", forced = "viewer", default = NA),
  log_tab = list(cap = "navigate", forced = "navigate", default = FALSE),
  markers = list(cap = "markers", forced = "markers", default = NA),
  connections = list(cap = "connections", forced = "connections_observer", default = NA),
  jobs = list(cap = "jobs", forced = "jobs", default = NA),
  hyperlinks = list(cap = "hyperlinks", forced = "hyperlinks", default = NA)
)

# What the IDE needs to offer, in words, for the error of an explicit TRUE.
ide_cap_text <- c(
  viewer = "a viewer (getOption(\"viewer\"))",
  navigate = "opening a file at a line (rstudioapi::navigateToFile())",
  markers = "a Markers pane (rstudioapi::sourceMarkers())",
  connections = "a Connections pane that shows package connections",
  connections_observer = "a Connections pane (getOption(\"connectionObserver\"))",
  jobs = "background jobs (rstudioapi::jobRunScript())",
  hyperlinks = "links in the console (cli::ansi_has_hyperlink_support())"
)

# TRUE when `expr` evaluates to TRUE; FALSE for anything else, errors included.
ide_probe <- function(expr) {
  tryCatch(isTRUE(expr), error = function(e) FALSE)
}

# A slow probe: a positive result is kept for the session (cli's rule: a
# negative one may change, e.g. before the IDE has attached).
ide_probe_cached <- function(key, probe) {
  if (isTRUE(ide_env$cache[[key]])) {
    return(TRUE)
  }
  ok <- ide_probe(probe())
  if (ok) {
    ide_env$cache[[key]] <- TRUE
  }
  ok
}

ide_interactive <- function() rlang::is_interactive()

ide_rstudioapi <- function() {
  pkg_installed("rstudioapi") && rstudioapi::isAvailable()
}

ide_has_fun <- function(name) {
  pkg_installed("rstudioapi") && rstudioapi::hasFun(name)
}

ide_name <- function(knitr) {
  if (knitr) {
    "knitr"
  } else if (Sys.getenv("POSITRON") == "1") {
    "positron"
  } else if (Sys.getenv("RSTUDIO") == "1") {
    "rstudio"
  } else if (Sys.getenv("TERM_PROGRAM") == "vscode") {
    "vscode"
  } else {
    "terminal"
  }
}

# Whether the IDE shows the connections given to `observer` (the
# connectionObserver option): not Positron's (its default Data Connections
# pane does not show them).  The IDE is read from where the observer's
# functions live (RStudio's "tools:rstudio" or calls of .rs.* functions,
# Positron's "tools:positron" or calls of .ps.* functions); only when that
# does not tell, from the environment variable POSITRON, which an RStudio
# started from a Positron terminal inherits.
ide_observer_shows <- function(observer) {
  kind <- tryCatch(ide_observer_kind(observer), error = function(e) NA_character_)
  if (is.na(kind)) {
    return(Sys.getenv("POSITRON") != "1")
  }
  kind != "positron"
}

ide_observer_kind <- function(observer) {
  f <- observer$connectionOpened
  if (!is.function(f)) {
    return(NA_character_)
  }
  env <- environment(f)
  while (is.environment(env) && !identical(env, emptyenv()) && !identical(env, globalenv())) {
    name <- environmentName(env)
    if (identical(name, "tools:positron")) {
      return("positron")
    }
    if (identical(name, "tools:rstudio")) {
      return("rstudio")
    }
    env <- parent.env(env)
  }
  code <- paste(deparse(body(f)), collapse = " ")
  if (grepl(".ps.", code, fixed = TRUE)) {
    return("positron")
  }
  if (grepl(".rs.", code, fixed = TRUE)) {
    return("rstudio")
  }
  NA_character_
}

# The capabilities of this R session, a named list of TRUE/FALSE plus `ide`.
# `refresh = TRUE` forgets the cached probes.
ide_caps <- function(refresh = FALSE) {
  if (refresh) {
    ide_env$cache <- list()
  }
  knitr <- ide_probe(getOption("knitr.in.progress"))
  observer <- ide_probe(!is.null(getOption("connectionObserver")))
  list(
    ide = tryCatch(ide_name(knitr), error = function(e) "terminal"),
    interactive = ide_probe(ide_interactive()),
    knitr = knitr,
    viewer = ide_probe(is.function(getOption("viewer"))),
    navigate = ide_probe_cached("navigate", function() ide_has_fun("navigateToFile")),
    markers = ide_probe_cached("markers", function() ide_has_fun("sourceMarkers")),
    connections_observer = observer,
    connections = observer && ide_observer_shows(getOption("connectionObserver")),
    # rstudioapi::jobRunScript() calls the IDE function runScriptJob
    jobs = ide_probe_cached("jobs", function() ide_has_fun("runScriptJob")),
    hyperlinks = ide_probe(cli::ansi_has_hyperlink_support()),
    addins = ide_probe_cached("addins", ide_rstudioapi)
  )
}

# A setting from option `opt`, else environment variable `env`: TRUE, FALSE
# or NA (auto); NULL when neither is set.
ide_setting <- function(opt, env) {
  val <- getOption(opt)
  if (!is.null(val)) {
    if (isTRUE(val) || isFALSE(val)) {
      return(val)
    }
    if (is.character(val) && length(val) == 1 && tolower(val) == "auto") {
      return(NA)
    }
    sasonr_abort(
      paste0("options(", opt, " = ) must be TRUE, FALSE or NULL."),
      "sasonr_ide_option"
    )
  }
  txt <- Sys.getenv(env)
  if (!nzchar(txt)) {
    return(NULL)
  }
  txt <- tolower(trimws(txt))
  if (!nzchar(txt) || txt == "auto") {
    return(NULL)
  }
  switch(
    txt,
    "true" = ,
    "1" = TRUE,
    "false" = ,
    "0" = FALSE,
    sasonr_abort(
      paste0("The environment variable ", env, " must be \"true\", \"false\" or \"auto\"."),
      "sasonr_ide_option"
    )
  )
}

# Whether IDE feature `name` (a name of ide_features) is to be used now.
ide_feature_on <- function(name, caps = ide_caps()) {
  feat <- ide_features[[name]]
  if (is.null(feat)) {
    rlang::abort(paste0("Unknown IDE feature: ", name), .internal = TRUE)
  }
  if (isFALSE(ide_setting("sasonr.ide", "SASONR_IDE"))) {
    return(FALSE)
  }
  # outside an interactive session no probe is needed (every submission of a
  # batch run asks)
  if (missing(caps) && !ide_probe(ide_interactive())) {
    return(FALSE)
  }
  if (!caps$interactive || caps$knitr) {
    return(FALSE)
  }
  opt <- paste0("sasonr.", name)
  env <- paste0("SASONR_", toupper(name))
  set <- ide_setting(opt, env)
  if (is.null(set)) {
    set <- feat$default
  }
  if (isFALSE(set)) {
    return(FALSE)
  }
  if (isTRUE(set)) {
    if (isTRUE(caps[[feat$forced]])) {
      return(TRUE)
    }
    sasonr_abort(
      paste0(
        opt,
        " = TRUE (option or environment variable ",
        env,
        ") needs ",
        ide_cap_text[[feat$forced]],
        ", which this R session (",
        caps$ide,
        ") does not offer. Unset it to use the feature only where it is available."
      ),
      "sasonr_ide_unavailable"
    )
  }
  isTRUE(caps[[feat$cap]])
}

# Calls the IDE function `fun` with `...` for feature `.feature`.  A failure
# never stops the run: it gives one warning per feature and session and
# returns NULL.  No call at all outside an interactive session or in knitr.
ide_call <- function(fun, ..., .feature, .caps = ide_caps()) {
  if (!.caps$interactive || .caps$knitr) {
    return(invisible(NULL))
  }
  tryCatch(
    fun(...),
    error = function(e) {
      ide_warn_once(.feature, conditionMessage(e))
      invisible(NULL)
    }
  )
}

# One warning per feature and R session (`key`: the feature; an invalid
# setting is warned about once, whichever feature reads it).
ide_warn_once <- function(feature, msg, key = feature) {
  if (key %in% ide_env$warned) {
    return(invisible())
  }
  ide_env$warned <- c(ide_env$warned, key)
  # only a feature with an option can be turned off (the addins cannot)
  hint <- if (feature %in% names(ide_features)) {
    paste0("; options(sasonr.", feature, " = FALSE) turns it off")
  } else {
    ""
  }
  rlang::warn(
    paste0(
      "The IDE call for the ",
      feature,
      " feature failed: ",
      msg,
      "\nsasonr goes on without it",
      hint,
      "."
    ),
    class = "sasonr_ide_warning",
    feature = feature
  )
  invisible()
}
