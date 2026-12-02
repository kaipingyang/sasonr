# Helpers of the IDE tests (test-ide*.R): mocked capabilities and a clean
# IDE setting.

# Capabilities of an interactive session in an IDE that offers everything,
# with `...` overriding single entries.
fake_caps <- function(...) {
  caps <- list(
    ide = "rstudio",
    interactive = TRUE,
    knitr = FALSE,
    viewer = TRUE,
    navigate = TRUE,
    markers = TRUE,
    connections_observer = TRUE,
    connections = TRUE,
    jobs = TRUE,
    hyperlinks = TRUE,
    addins = TRUE
  )
  utils::modifyList(caps, list(...))
}

# No setting from the environment of the test run, and a fresh IDE state
# (warnings given, cached probes, results pages shown).
local_ide_clean <- function(env = parent.frame()) {
  vars <- c(
    "SASONR_IDE",
    "SASONR_RESULTS_PAGE",
    "SASONR_LOG_TAB",
    "SASONR_MARKERS",
    "SASONR_CONNECTIONS",
    "SASONR_JOBS",
    "SASONR_HYPERLINKS"
  )
  withr::local_envvar(setNames(rep(NA, length(vars)), vars), .local_envir = env)
  opts <- paste0("sasonr.", c("ide", names(ide_features)))
  withr::local_options(setNames(vector("list", length(opts)), opts), .local_envir = env)
  old <- list(
    warned = ide_env$warned,
    cache = ide_env$cache,
    pages = ide_env$pages,
    programs = ide_env$programs,
    markers_shown = ide_env$markers_shown,
    connections = ide_env$connections,
    conn_refs = ide_env$conn_refs,
    jobs = ide_env$jobs,
    logtabs = ide_env$logtabs
  )
  ide_env$warned <- character()
  ide_env$cache <- list()
  ide_env$pages <- new.env(parent = emptyenv())
  ide_env$programs <- list()
  ide_env$markers_shown <- FALSE
  ide_env$connections <- list()
  ide_env$conn_refs <- list()
  ide_env$jobs <- list()
  ide_env$logtabs <- list()
  withr::defer(
    {
      ide_env$warned <- old$warned
      ide_env$cache <- old$cache
      ide_env$pages <- old$pages
      ide_env$programs <- old$programs
      ide_env$markers_shown <- old$markers_shown
      ide_env$connections <- old$connections
      ide_env$conn_refs <- old$conn_refs
      ide_env$jobs <- old$jobs
      ide_env$logtabs <- old$logtabs
    },
    envir = env
  )
}
