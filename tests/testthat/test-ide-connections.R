# The session in the Connections pane (spec 13, step 4): the model
# (libraries, members, variables, preview), the connection observer adapter
# and its wiring through the session events.  The observer is mocked: it
# records its calls (helper-ide.R for the capabilities).

cn_prog <- "
data trial;
  length arm $ 6;
  input id arm $ dose visit;
  label dose = 'Dose (mg)';
  format visit date9.;
  datalines;
1 A 10 22000
2 B 20 22001
3 A 30 22002
4 B 40 22003
;
run;
"

# A connection observer that records its calls (`obs$calls`: one entry per
# call, list(fun, args)) and keeps the connection it was given (`obs$con`).
cn_observer <- function(fail = NULL) {
  obs <- new.env()
  obs$calls <- list()
  rec <- function(fun) {
    function(...) {
      if (identical(fail, fun)) {
        stop("the pane is busy")
      }
      args <- list(...)
      obs$calls[[length(obs$calls) + 1L]] <- list(fun = fun, args = args)
      if (fun == "connectionOpened") {
        obs$con <- args
      }
      invisible()
    }
  }
  # the functions with the arguments of RStudio's connection observer: an
  # argument without a default must be given (RStudio's own observer
  # catches the error, and the pane stays empty)
  contract <- function(fun, f) {
    force(f)
    function(...) {
      args <- list(...)
      formals_needed <- names(Filter(function(x) identical(x, quote(expr = )), formals(f)))
      missing_args <- setdiff(formals_needed, names(args))
      if (length(missing_args)) {
        stop("argument \"", missing_args[[1]], "\" is missing, with no default")
      }
      do.call(rec(fun), args)
    }
  }
  obs$observer <- list(
    connectionOpened = contract(
      "connectionOpened",
      function(
        type,
        host,
        displayName,
        icon = NULL,
        connectCode,
        disconnect,
        listObjectTypes,
        listObjects,
        listColumns,
        previewObject,
        connectionObject,
        actions = NULL
      ) {
        NULL
      }
    ),
    connectionClosed = contract("connectionClosed", function(type, host) NULL),
    connectionUpdated = contract("connectionUpdated", function(type, host, hint) NULL)
  )
  obs
}

cn_funs <- function(obs) vapply(obs$calls, `[[`, "", "fun")

# An interactive session in an IDE with a Connections pane (the mocked
# observer); `caps` overrides capabilities.
cn_local_ide <- function(..., fail = NULL, env = parent.frame()) {
  local_ide_clean(env)
  obs <- cn_observer(fail)
  local_mocked_bindings(
    ide_interactive = function() TRUE,
    ide_caps = function(refresh = FALSE) fake_caps(...),
    .env = env
  )
  withr::local_options(
    connectionObserver = obs$observer,
    viewer = function(url, ...) invisible(),
    knitr.in.progress = NULL,
    sasonr.results_page = FALSE,
    sasonr.markers = FALSE,
    .local_envir = env
  )
  obs
}

test_that("a new session opens a connection and a submission updates it", {
  obs <- cn_local_ide()
  s <- sas_session()
  expect_identical(cn_funs(obs), "connectionOpened")
  expect_identical(obs$con$type, "sasonr")
  expect_identical(obs$con$host, s$id)
  # the pane keeps no reference to the session
  # the connection object names the session; it holds no reference to it
  expect_s3_class(obs$con$connectionObject, "sasonr_connection")
  expect_identical(unclass(obs$con$connectionObject), list(id = s$id))
  sas_run(cn_prog, session = s)
  expect_identical(cn_funs(obs), c("connectionOpened", "connectionUpdated"))
  expect_identical(obs$calls[[2]]$args$host, s$id)
  sas_session_close(s)
  expect_identical(cn_funs(obs)[3], "connectionClosed")
  expect_identical(obs$calls[[3]]$args$host, s$id)
  expect_null(ide_env$connections[[s$id]])
})

test_that("listObjects gives the libraries and the members of a library", {
  obs <- cn_local_ide()
  withr::local_options(sasonr.sashelp_dir = "")
  withr::local_envvar(SASONR_SASHELP_DIR = "")
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(cn_prog, session = s)
  sas_run("data b; x = 1; run;", session = s)
  expect_identical(obs$con$listObjectTypes(), ide_conn_object_types())
  libs <- obs$con$listObjects()
  expect_identical(libs$name, "WORK")
  expect_identical(libs$type, "schema")
  mem <- obs$con$listObjects(schema = "WORK")
  expect_identical(mem$name, c("B", "TRIAL"))
  expect_identical(mem$type, c("table", "table"))
})

test_that("listColumns gives the type, length, format and label of each variable", {
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(cn_prog, session = s)
  cols <- obs$con$listColumns(schema = "WORK", table = "TRIAL")
  expect_identical(cols$name, c("arm", "id", "dose", "visit"))
  expect_identical(
    cols$type,
    c("Char 6", "Num 8", 'Num 8 "Dose (mg)"', "Num 8 DATE9.")
  )
})

test_that("previewObject gives at most rowLimit rows as sas_view() shows them", {
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(cn_prog, session = s)
  p <- obs$con$previewObject(rowLimit = 2, schema = "WORK", table = "TRIAL")
  expect_s3_class(p, "data.frame")
  expect_identical(nrow(p), 2L)
  expect_identical(lapply(p, as.vector), lapply(sas_view(s, "trial")[1:2, ], as.vector))
  expect_identical(p$arm, c("A", "B"))
  # formatted values, labels as column labels
  expect_identical(p$visit, c("26MAR2020", "27MAR2020"))
  expect_identical(attr(p$dose, "label"), "Dose (mg)")
  expect_identical(
    nrow(obs$con$previewObject(rowLimit = 100, schema = "WORK", table = "TRIAL")),
    4L
  )
})

test_that("the pane does not change the session", {
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(cn_prog, session = s)
  before <- list(work = sas_work(s, trim = FALSE), meta = sas_meta(s))
  obs$con$listObjects()
  obs$con$listObjects(schema = "WORK")
  obs$con$listColumns(schema = "WORK", table = "TRIAL")
  obs$con$previewObject(rowLimit = 2, schema = "WORK", table = "TRIAL")
  expect_identical(list(work = sas_work(s, trim = FALSE), meta = sas_meta(s)), before)
})

test_that("SASHELP is listed from its column attributes, and its preview reads rowLimit rows", {
  skip_if_not_installed("haven")
  dir <- withr::local_tempdir()
  df <- data.frame(Name = c("Alfred", "Alice", "Barbara"), Age = c(14, 13, 13))
  haven::write_sas(df, file.path(dir, "kids.sas7bdat"))
  utils::write.csv(
    data.frame(
      memname = "KIDS",
      varnum = c(2, 1),
      name = c("Age", "Name"),
      type = c("num", "char"),
      length = c(8, 8),
      format = c("", ""),
      informat = c("", ""),
      label = c("Age in years", "")
    ),
    file.path(dir, "kids_meta.csv"),
    row.names = FALSE
  )
  # a .sas7bdat member without its attribute file is not listed
  file.copy(file.path(dir, "kids.sas7bdat"), file.path(dir, "nometa.sas7bdat"))
  obs <- cn_local_ide()
  withr::local_options(sasonr.sashelp_dir = dir)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_identical(obs$con$listObjects()$name, c("WORK", "SASHELP"))
  expect_identical(obs$con$listObjects(schema = "SASHELP")$name, "KIDS")
  reads <- list()
  read_sas <- haven::read_sas
  local_mocked_bindings(
    read_sas = function(data_file, ..., n_max = Inf) {
      reads[[length(reads) + 1L]] <<- n_max
      read_sas(data_file, ..., n_max = n_max)
    },
    .package = "haven"
  )
  cols <- obs$con$listColumns(schema = "SASHELP", table = "KIDS")
  expect_identical(cols$name, c("Name", "Age"))
  expect_identical(cols$type, c("Char 8", 'Num 8 "Age in years"'))
  # the variables come from the attribute file: the data set is not read
  expect_length(reads, 0L)
  p <- obs$con$previewObject(rowLimit = 2, schema = "SASHELP", table = "KIDS")
  expect_identical(reads, list(2L))
  expect_identical(nrow(p), 2L)
  expect_identical(p$Name, c("Alfred", "Alice"))
})

test_that("a LIBNAME library lists its transport file member", {
  skip_if_not_installed("haven")
  dir <- withr::local_tempdir()
  xpt <- file.path(dir, "dm.xpt")
  df <- data.frame(USUBJID = c("01", "02", "03"), AGE = c(30, 41, 52))
  attr(df$AGE, "label") <- "Age"
  haven::write_xpt(df, xpt, version = 5, name = "DM")
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(paste0("libname tr xport '", xpt, "';"), session = s)
  expect_true("TR" %in% obs$con$listObjects()$name)
  expect_identical(obs$con$listObjects(schema = "TR")$name, "DM")
  cols <- obs$con$listColumns(schema = "TR", table = "DM")
  expect_identical(cols$name, c("USUBJID", "AGE"))
  expect_identical(cols$type, c("Char 2", 'Num 8 "Age"'))
  p <- obs$con$previewObject(rowLimit = 1, schema = "TR", table = "DM")
  expect_identical(p$USUBJID, "01")
  expect_identical(as.vector(p$AGE), "30")
  expect_identical(attr(p$AGE, "label"), "Age")
  expect_identical(sas_view(s, "tr.dm")$AGE, structure(c("30", "41", "52"), label = "Age"))
})

test_that("sas_connect() and sas_disconnect() open and close the connection", {
  obs <- cn_local_ide()
  withr::local_options(sasonr.connections = FALSE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_length(obs$calls, 0L)
  expect_true(sas_connect(s))
  expect_identical(cn_funs(obs), "connectionOpened")
  sas_run("data a; x = 1; run;", session = s)
  expect_identical(cn_funs(obs)[2], "connectionUpdated")
  expect_true(sas_disconnect(s))
  expect_identical(cn_funs(obs)[3], "connectionClosed")
  expect_false(sas_disconnect(s))
  # the disconnect button of the pane takes the session out of it
  sas_connect(s)
  obs$con$disconnect()
  expect_identical(cn_funs(obs)[5], "connectionClosed")
  expect_null(ide_env$connections[[s$id]])
  expect_identical(names(sas_work(s)), "a")
})

test_that("the option FALSE and sasonr.ide = FALSE give no connection", {
  obs <- cn_local_ide()
  withr::local_options(sasonr.connections = FALSE)
  s <- sas_session()
  sas_run(cn_prog, session = s)
  sas_session_close(s)
  expect_length(obs$calls, 0L)
  withr::local_options(sasonr.connections = NULL, sasonr.ide = FALSE)
  s <- sas_session()
  expect_false(sas_connect(s))
  sas_run(cn_prog, session = s)
  sas_session_close(s)
  expect_length(obs$calls, 0L)
})

test_that("without a Connections pane nothing is called; TRUE stops the first submission", {
  obs <- cn_local_ide(connections = FALSE, connections_observer = FALSE)
  withr::local_options(connectionObserver = NULL)
  s <- sas_session()
  sas_run(cn_prog, session = s)
  expect_error(sas_connect(s), class = "sasonr_ide_unavailable")
  sas_session_close(s)
  # sas_session() itself does not fail: the session is not lost
  withr::local_options(sasonr.connections = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_s3_class(s, "SasSession")
  expect_error(sas_run("data a; x = 1; run;", session = s), class = "sasonr_ide_unavailable")
  expect_error(sas_connect(s), class = "sasonr_ide_unavailable")
  expect_length(sas_work(s), 0L)
  expect_length(obs$calls, 0L)
  withr::local_envvar(SASONR_CONNECTIONS = "true")
  withr::local_options(sasonr.connections = NULL)
  s2 <- sas_session()
  withr::defer(sas_session_close(s2))
  expect_error(sas_run("data a; x = 1; run;", session = s2), class = "sasonr_ide_unavailable")
})

test_that("Positron: no automatic connection, sas_connect() and TRUE use the observer", {
  obs <- cn_local_ide(ide = "positron", connections = FALSE)
  s <- sas_session()
  expect_length(obs$calls, 0L)
  expect_true(sas_connect(s))
  sas_session_close(s)
  expect_identical(cn_funs(obs), c("connectionOpened", "connectionClosed"))
  withr::local_options(sasonr.connections = TRUE)
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_identical(cn_funs(obs)[3], "connectionOpened")
})

test_that("a failing observer gives one warning and the run goes on", {
  obs <- cn_local_ide(fail = "connectionUpdated")
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_warning(
    res <- sas_run(cn_prog, session = s),
    class = "sasonr_ide_warning"
  )
  expect_identical(nrow(res$work$trial), 4L)
  expect_no_warning(sas_run("data b; x = 1; run;", session = s))
  expect_identical(names(sas_work(s)), c("b", "trial"))
})

test_that("a failing callback of the pane gives one warning and an empty answer", {
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  expect_warning(
    cols <- obs$con$listColumns(schema = "WORK", table = "NOPE"),
    class = "sasonr_ide_warning"
  )
  expect_identical(nrow(cols), 0L)
  expect_no_warning(obs$con$previewObject(rowLimit = 5, schema = "WORK", table = "NOPE"))
})

test_that("no IDE call outside an interactive session or in knitr", {
  obs <- cn_local_ide(interactive = FALSE)
  s <- sas_session()
  expect_false(sas_connect(s))
  sas_run(cn_prog, session = s)
  expect_false(sas_disconnect(s))
  sas_session_close(s)
  expect_length(obs$calls, 0L)
  obs <- cn_local_ide(knitr = TRUE)
  s <- sas_session()
  expect_false(sas_connect(s))
  sas_run(cn_prog, session = s)
  sas_session_close(s)
  expect_length(obs$calls, 0L)
})

test_that("the type text has the length, format and label of a variable", {
  expect_identical(
    ide_conn_type_text(
      c("char", "num", "num", "char"),
      c(8L, 8L, NA, 200L),
      c("", "DATE9.", "best12.", "$CHAR200."),
      c("", "", "Visit", 'Say "hi"')
    ),
    c("Char 8", "Num 8 DATE9.", 'Num BEST12. "Visit"', 'Char 200 $CHAR200. "Say ""hi"""')
  )
})

# A transport file with two members of two variables each: the members of
# two single-member files, the second without its library header.
cn_two_member_xpt <- function(dir) {
  a <- file.path(dir, "a.xpt")
  b <- file.path(dir, "b.xpt")
  haven::write_xpt(
    data.frame(USUBJID = c("01", "02"), AGE = c(30, 41)),
    a,
    version = 5,
    name = "DM"
  )
  haven::write_xpt(data.frame(USUBJID = c("09"), AESEQ = c(7)), b, version = 5, name = "AE")
  rb <- function(f) readBin(f, "raw", file.info(f)$size)
  out <- file.path(dir, "two.xpt")
  writeBin(c(rb(a), rb(b)[-seq_len(240L)]), out)
  out
}

test_that("a member of a transport file with several members has no preview, never wrong data", {
  skip_if_not_installed("haven")
  xpt <- cn_two_member_xpt(withr::local_tempdir())
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  s$libs$tr <- list(engine = "XPORT", path = xpt)
  expect_identical(obs$con$listObjects(schema = "TR")$name, c("AE", "DM"))
  expect_identical(obs$con$listColumns(schema = "TR", table = "AE")$name, c("USUBJID", "AESEQ"))
  p <- obs$con$previewObject(rowLimit = 5, schema = "TR", table = "AE")
  expect_identical(nrow(p), 0L)
  expect_identical(names(p), c("USUBJID", "AESEQ"))
  p <- obs$con$previewObject(rowLimit = 5, schema = "TR", table = "DM")
  expect_identical(nrow(p), 0L)
})

test_that("the members of a transport file are read once per version of the file", {
  skip_if_not_installed("haven")
  dir <- withr::local_tempdir()
  xpt <- file.path(dir, "dm.xpt")
  haven::write_xpt(data.frame(USUBJID = c("01", "02")), xpt, version = 5, name = "DM")
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  s$libs$tr <- list(engine = "XPORT", path = xpt)
  n <- 0L
  real <- xpt_meta
  local_mocked_bindings(xpt_meta = function(path) {
    n <<- n + 1L
    real(path)
  })
  obs$con$listObjects(schema = "TR")
  obs$con$listObjects(schema = "TR")
  obs$con$listColumns(schema = "TR", table = "DM")
  sas_run("data a; x = 1; run;", session = s)
  obs$con$listObjects(schema = "TR")
  expect_identical(n, 1L)
  haven::write_xpt(
    data.frame(USUBJID = c("01", "02", "03"), AGE = 1:3),
    xpt,
    version = 5,
    name = "DM"
  )
  Sys.setFileTime(xpt, Sys.time() + 5)
  expect_identical(obs$con$listColumns(schema = "TR", table = "DM")$name, c("USUBJID", "AGE"))
  expect_identical(n, 2L)
})

test_that("a BASE library lists its .sas7bdat members with their attributes", {
  skip_if_not_installed("haven")
  dir <- withr::local_tempdir()
  df <- data.frame(arm = c("A", "BB"), dose = c(10, 20))
  attr(df$dose, "label") <- "Dose"
  suppressWarnings(haven::write_sas(df, file.path(dir, "Trial.SAS7BDAT")))
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  sas_run(paste0("libname lb '", dir, "';"), session = s)
  expect_identical(obs$con$listObjects(schema = "LB")$name, "TRIAL")
  cols <- obs$con$listColumns(schema = "LB", table = "TRIAL")
  expect_identical(cols$name, c("arm", "dose"))
  expect_match(cols$type[1], "^Char( 2)?$")
  expect_match(cols$type[2], '^Num( 8)? "Dose"$')
  p <- obs$con$previewObject(rowLimit = 1, schema = "LB", table = "TRIAL")
  expect_identical(p$arm, "A")
  expect_identical(as.vector(p$dose), "10")
})

test_that("the pane holds no reference to the session; a collected session is closed", {
  obs <- cn_local_ide()
  local({
    s <- sas_session()
    invisible(NULL)
  })
  gc()
  gc()
  expect_identical(cn_funs(obs), c("connectionOpened", "connectionClosed"))
  expect_length(ide_env$connections, 0L)
  expect_identical(nrow(obs$con$listObjects()), 0L)
})

test_that("the disconnect button closes the connection also with sasonr.ide = FALSE", {
  obs <- cn_local_ide()
  s <- sas_session()
  withr::defer(sas_session_close(s))
  withr::local_options(sasonr.ide = FALSE)
  obs$con$disconnect()
  expect_identical(cn_funs(obs), c("connectionOpened", "connectionClosed"))
  expect_length(ide_env$connections, 0L)
})

# A connection observer whose functions live in an environment named `name`.
cn_named_observer <- function(name) {
  e <- new.env()
  attr(e, "name") <- name
  f <- function(...) invisible()
  environment(f) <- e
  list(connectionOpened = f, connectionClosed = f, connectionUpdated = f)
}

test_that("the Connections capability comes from the observer, the variable POSITRON only as a fallback", {
  local_ide_clean()
  withr::local_options(connectionObserver = cn_named_observer("tools:rstudio"))
  withr::local_envvar(POSITRON = "1")
  caps <- ide_caps(refresh = TRUE)
  expect_true(caps$connections)
  withr::local_options(connectionObserver = cn_named_observer("tools:positron"))
  withr::local_envvar(POSITRON = NA)
  caps <- ide_caps(refresh = TRUE)
  expect_false(caps$connections)
  expect_true(caps$connections_observer)
  withr::local_options(connectionObserver = cn_named_observer("somewhere"))
  expect_true(ide_caps(refresh = TRUE)$connections)
  withr::local_envvar(POSITRON = "1")
  expect_false(ide_caps(refresh = TRUE)$connections)
})
