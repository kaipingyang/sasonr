# The IDE capability layer (spec 13, step 1): capabilities, settings and
# guarded IDE calls.  No real IDE is needed: the probes are mocked.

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

# No setting from the environment of the test run.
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
  old <- list(warned = ide_env$warned, cache = ide_env$cache)
  ide_env$warned <- character()
  ide_env$cache <- list()
  withr::defer(
    {
      ide_env$warned <- old$warned
      ide_env$cache <- old$cache
    },
    envir = env
  )
}

test_that("ide_caps() probes each capability and never fails", {
  local_ide_clean()
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_has_fun = function(name) name %in% c("navigateToFile", "jobRunScript"),
    ide_rstudioapi = function() stop("no IDE")
  )
  withr::local_options(
    viewer = function(url, ...) NULL,
    connectionObserver = NULL,
    knitr.in.progress = NULL
  )
  withr::local_envvar(POSITRON = NA, RSTUDIO = "1")
  caps <- ide_caps(refresh = TRUE)
  expect_true(caps$interactive)
  expect_false(caps$knitr)
  expect_true(caps$viewer)
  expect_true(caps$navigate)
  expect_false(caps$markers)
  expect_true(caps$jobs)
  expect_false(caps$connections)
  expect_false(caps$addins)
  expect_identical(caps$ide, "rstudio")
  expect_true(all(vapply(caps[-1], is.logical, logical(1))))
})

test_that("ide_caps() reports knitr and the IDE name", {
  local_ide_clean()
  withr::local_options(knitr.in.progress = TRUE)
  expect_true(ide_caps()$knitr)
  expect_identical(ide_caps()$ide, "knitr")
  withr::local_options(knitr.in.progress = NULL)
  withr::local_envvar(POSITRON = "1", RSTUDIO = NA)
  expect_identical(ide_caps()$ide, "positron")
  withr::local_envvar(POSITRON = NA, RSTUDIO = NA, TERM_PROGRAM = "vscode")
  expect_identical(ide_caps()$ide, "vscode")
  withr::local_envvar(TERM_PROGRAM = NA)
  expect_identical(ide_caps()$ide, "terminal")
})

test_that("ide_caps() caches positive slow probes only", {
  local_ide_clean()
  calls <- 0
  answer <- FALSE
  local_mocked_bindings(ide_has_fun = function(name) {
    if (name == "sourceMarkers") {
      calls <<- calls + 1
      answer
    } else {
      FALSE
    }
  })
  expect_false(ide_caps(refresh = TRUE)$markers)
  expect_false(ide_caps()$markers)
  expect_identical(calls, 2)
  answer <- TRUE
  expect_true(ide_caps()$markers)
  answer <- FALSE
  expect_true(ide_caps()$markers)
  expect_identical(calls, 3)
  expect_false(ide_caps(refresh = TRUE)$markers)
  expect_identical(calls, 4)
})

test_that("connections are off by default in Positron", {
  local_ide_clean()
  withr::local_options(connectionObserver = list(connectionOpened = function(...) NULL))
  withr::local_envvar(POSITRON = NA)
  expect_true(ide_caps()$connections)
  withr::local_envvar(POSITRON = "1")
  caps <- ide_caps()
  caps$interactive <- TRUE
  expect_false(caps$connections)
  expect_true(caps$connections_observer)
  # auto: off; an explicit TRUE uses the legacy pane
  expect_false(ide_feature_on("connections", caps))
  withr::local_options(sasonr.connections = TRUE)
  expect_true(ide_feature_on("connections", caps))
  caps$connections_observer <- FALSE
  expect_error(ide_feature_on("connections", caps), class = "sasonr_ide_unavailable")
})

test_that("each feature: auto follows the capability, FALSE is off", {
  local_ide_clean()
  for (name in setdiff(names(ide_features), "log_tab")) {
    cap <- ide_features[[name]]$cap
    expect_true(ide_feature_on(name, fake_caps()), label = name)
    expect_false(ide_feature_on(name, do.call(fake_caps, setNames(list(FALSE), cap))), label = name)
    withr::with_options(setNames(list(FALSE), paste0("sasonr.", name)), {
      expect_false(ide_feature_on(name, fake_caps()), label = name)
    })
  }
})

test_that("the log tab is off by default", {
  local_ide_clean()
  expect_false(ide_feature_on("log_tab", fake_caps()))
  withr::local_options(sasonr.log_tab = TRUE)
  expect_true(ide_feature_on("log_tab", fake_caps()))
})

test_that("TRUE without the capability fails loud", {
  local_ide_clean()
  for (name in names(ide_features)) {
    forced <- ide_features[[name]]$forced
    caps <- do.call(fake_caps, setNames(list(FALSE), forced))
    withr::with_options(setNames(list(TRUE), paste0("sasonr.", name)), {
      expect_error(ide_feature_on(name, caps), class = "sasonr_ide_unavailable")
      expect_true(ide_feature_on(name, fake_caps()), label = name)
    })
  }
  withr::local_options(sasonr.markers = TRUE)
  expect_snapshot(
    ide_feature_on("markers", fake_caps(ide = "vscode", markers = FALSE)),
    error = TRUE
  )
})

test_that("the option comes before the environment variable", {
  local_ide_clean()
  withr::local_envvar(SASONR_MARKERS = "false")
  expect_false(ide_feature_on("markers", fake_caps()))
  withr::local_options(sasonr.markers = TRUE)
  expect_true(ide_feature_on("markers", fake_caps()))
  withr::local_options(sasonr.markers = NULL)
  withr::local_envvar(SASONR_MARKERS = "auto")
  expect_true(ide_feature_on("markers", fake_caps()))
  withr::local_envvar(SASONR_LOG_TAB = "TRUE")
  expect_true(ide_feature_on("log_tab", fake_caps()))
  withr::local_envvar(SASONR_LOG_TAB = "yes")
  expect_error(ide_feature_on("log_tab", fake_caps()), class = "sasonr_ide_option")
  withr::local_envvar(SASONR_LOG_TAB = NA)
  withr::local_options(sasonr.log_tab = "on")
  expect_error(ide_feature_on("log_tab", fake_caps()), class = "sasonr_ide_option")
})

test_that("sasonr.ide = FALSE or SASONR_IDE=false turns everything off", {
  local_ide_clean()
  withr::local_options(sasonr.ide = FALSE, sasonr.markers = TRUE)
  for (name in names(ide_features)) {
    expect_false(ide_feature_on(name, fake_caps()), label = name)
  }
  withr::local_options(sasonr.ide = NULL)
  withr::local_envvar(SASONR_IDE = "false")
  for (name in names(ide_features)) {
    expect_false(ide_feature_on(name, fake_caps()), label = name)
  }
  # the option wins over the variable
  withr::local_options(sasonr.ide = TRUE)
  expect_true(ide_feature_on("markers", fake_caps()))
})

test_that("non-interactive sessions and knitr use no feature", {
  local_ide_clean()
  withr::local_options(sasonr.markers = TRUE, sasonr.log_tab = TRUE)
  for (caps in list(fake_caps(interactive = FALSE), fake_caps(knitr = TRUE))) {
    for (name in names(ide_features)) {
      expect_false(ide_feature_on(name, caps), label = name)
    }
    called <- FALSE
    expect_null(ide_call(function() called <<- TRUE, .feature = "markers", .caps = caps))
    expect_false(called)
  }
})

test_that("the tests themselves run without an interactive IDE", {
  local_ide_clean()
  caps <- ide_caps()
  expect_false(caps$interactive)
  for (name in names(ide_features)) {
    expect_false(ide_feature_on(name), label = name)
  }
})

test_that("ide_call() passes the value through", {
  local_ide_clean()
  expect_identical(
    ide_call(function(x, y) x + y, 1, 2, .feature = "markers", .caps = fake_caps()),
    3
  )
})

test_that("a failing IDE call warns once per feature and returns NULL", {
  local_ide_clean()
  boom <- function(...) stop("the pane is gone")
  expect_warning(
    res <- ide_call(boom, .feature = "markers", .caps = fake_caps()),
    class = "sasonr_ide_warning"
  )
  expect_null(res)
  expect_no_warning(res <- ide_call(boom, .feature = "markers", .caps = fake_caps()))
  expect_null(res)
  expect_warning(ide_call(boom, .feature = "jobs", .caps = fake_caps()), "jobs feature failed")
})

test_that("a failing rstudioapi function is caught", {
  local_ide_clean()
  skip_if_not_installed("rstudioapi")
  local_mocked_bindings(
    navigateToFile = function(...) stop("RStudio not running"),
    .package = "rstudioapi"
  )
  expect_warning(
    res <- ide_call(
      rstudioapi::navigateToFile,
      "x.log",
      2,
      .feature = "log_tab",
      .caps = fake_caps()
    ),
    "RStudio not running",
    class = "sasonr_ide_warning"
  )
  expect_null(res)
})
