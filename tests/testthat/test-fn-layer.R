# Calls of the function layer (R/zzz_fn_layer.R), direct or inside a submission, pass the same gates as
# the functions in a SAS program: the feature registry (strict mode), the
# format registry for PUT()/INPUT(), the argument domain of the policy table,
# and data errors as warnings of class sasonr_data_error.

fn_layer_exports <- function() {
  fn <- grep("^sas_fn_", getNamespaceExports("sasonr.functions"), value = TRUE)
  # a replacement function (`sas_fn_substr<-`) is the left-hand SUBSTR
  # assignment, not a SAS function call
  fn[!endsWith(fn, "<-")]
}

test_that("every exported SAS function goes through the direct-call gate", {
  # the parts of every body, compared once over all exports
  fns <- fn_layer_exports()
  parts <- lapply(stats::setNames(fns, fns), function(fn) {
    f <- getExportedValue("sasonr.functions", fn)
    b <- body(f)
    k <- length(b)
    # a pure function first tries its distinct rows (fn_dedupe.R)
    pure <- sub("^sas_fn_", "", fn) %in% sasonr.functions:::fn_dd_pure
    list(
      dedupe = if (pure) as.character(b[[2]][[3]][[2]][[3]][[1]]) else "fn_dd_wrapper",
      fast = as.character(b[[k - 1L]][[2]][[1]]),
      call = as.character(b[[k]][[1]]),
      formals_same = identical(
        formals(f),
        formals(sasonr.functions:::fn_layer_impl[[sub("^sas_fn_", "", fn)]])
      )
    )
  })
  want <- list(
    dedupe = "fn_dd_wrapper",
    fast = "fn_layer_fast",
    call = "fn_layer_call",
    formals_same = TRUE
  )
  expect_identical(parts, lapply(parts, function(p) want))
})

test_that("approximate and unsupported functions fail loud in strict mode and run otherwise", {
  reg <- sas_feature_registry("functions")
  for (fn in fn_layer_exports()) {
    st <- sasonr.functions:::feature_status("function", sub("^sas_fn_", "", fn))
    if (
      !sasonr.functions:::feature_gated(st) ||
        sub("^sas_fn_", "", fn) %in% sasonr.functions:::fn_layer_queue_fns
    ) {
      next
    }
    # the gate comes before the arguments are used
    expect_error(
      getExportedValue("sasonr.functions", fn)(),
      class = "sasonr_strict_error",
      info = fn
    )
  }
  expect_error(sas_fn_probt(1.5, 10), class = "sasonr_strict_error")
  expect_error(sas_fn_exp(1), class = "sasonr_strict_error")
  # the direct-call warning comes once per session (rlang .frequency = "once");
  # verbose shows it here whatever other test files ran first in this process
  withr::local_options(sasonr.strict = FALSE, rlib_warning_verbosity = "verbose")
  expect_warning(v <- sas_fn_probt(1.5, 10), class = "sasonr_strict_warning")
  expect_equal(v, 0.9177463367772799, tolerance = 1e-12)
  expect_warning(v <- sas_fn_exp(0), class = "sasonr_strict_warning")
  expect_identical(v, 1)
})

test_that("supported functions run without a condition", {
  expect_identical(sas_fn_round(2.5), 3)
  expect_identical(sas_fn_cats("a ", " b"), "ab")
  expect_identical(sas_fn_sqrt(c(4, 9)), c(2, 3))
})

test_that("arguments outside the exact domain go through the strict gate in direct calls", {
  dom_points <- list(
    anyalnum = list("a", 1e+15),
    anyalpha = list("a", 1e+15),
    anydigit = list("a", 1e+15),
    anylower = list("a", 1e+15),
    anypunct = list("a", 1e+15),
    anyspace = list("a", 1e+15),
    anyupper = list("a", 1e+15),
    byte = list(0.5),
    cdf = list("NORMAL", 1e+300),
    cinv = list(1e+300, 0.5),
    collate = list(0.5),
    comb = list(1152921504606846976, 0.5),
    cos = list(1e+15),
    datdif = list(1e+15, 0.5, "a"),
    datejul = list(171.5),
    datepart = list(1e+14),
    day = list(1e+15),
    dhms = list(1e+15, 0.5, 0.5, 0.5),
    findw = list("a", "a", 0.5),
    finv = list(1e+300, 0.5, 0.5),
    gamma = list(171.5),
    gcd = list(1e+300, 0.5),
    geomean = list(1e+300, 0.5),
    harmean = list(1e+300, 0.5),
    hms = list(1e+300, 0.5, 0.5),
    hour = list(1e+15),
    indexw = list("a", "a", "a"),
    inputn = list("a", "a", -0.5),
    juldate = list(1e+15),
    juldate7 = list(1e+15),
    lcm = list(1e+300, 0.5),
    logcdf = list("NORMAL", 1e+300),
    logpdf = list("NORMAL", 1e+300),
    logsdf = list("NORMAL", 1e+300),
    mdy = list(1152921504606846976, 0.5, 0.5),
    minute = list(1e+15),
    mod = list(1152921504606846976, 0.5),
    modz = list(1152921504606846976, 0.5),
    month = list(1e+15),
    notalnum = list("a", 1e+15),
    notalpha = list("a", 1e+15),
    notdigit = list("a", 1e+15),
    notlower = list("a", 1e+15),
    notpunct = list("a", 1e+15),
    notspace = list("a", 1e+15),
    notupper = list("a", 1e+15),
    pdf = list("NORMAL", 1e+300),
    perm = list(1e+300),
    poisson = list(1e+300, 0.5),
    probbnml = list(1e+300, 0.5, 0.5),
    probchi = list(1e+300, 0.5),
    probf = list(1e+300, 0.5, 0.5),
    probt = list(1e+300, 0.5),
    putn = list(0.5, "a", -0.5),
    qtr = list(1e+15),
    quantile = list("NORMAL", 1e+300),
    `repeat` = list("a", 1152921504606846976),
    sdf = list("NORMAL", 1e+300),
    second = list(1e+15),
    sin = list(1e+15),
    substrn = list(0.5, 1e+15),
    tan = list(1e+15),
    timepart = list(1e+14),
    tinv = list(1e+300, 0.5),
    week = list(1e+15),
    weekday = list(1e+15),
    year = list(1e+15),
    yrdif = list(1e+15, 0.5)
  )
  for (nm in c(
    "byte",
    "collate",
    "datejul",
    "dhms",
    "gcd",
    "harmean",
    "hms",
    "lcm",
    "weekday",
    "anyalnum",
    "cos",
    "datdif",
    "datepart",
    "day",
    "gamma",
    "hour",
    "juldate",
    "mdy",
    "sin",
    "tan",
    "timepart",
    "week",
    "year"
  )) {
    expect_true(nm %in% names(dom_points), info = nm)
  }
  # strict mode fails loud; with sasonr.strict = FALSE the call runs and warns
  for (nm in names(dom_points)) {
    f <- getExportedValue("sasonr.functions", paste0("sas_fn_", nm))
    expect_error(
      withr::with_options(list(sasonr.strict = TRUE), do.call(f, dom_points[[nm]])),
      class = "sasonr_strict_error",
      info = nm
    )
    w <- NULL
    withr::with_options(
      list(sasonr.strict = FALSE, rlib_warning_verbosity = "verbose"),
      withCallingHandlers(
        try(do.call(f, dom_points[[nm]]), silent = TRUE),
        warning = function(x) {
          if (inherits(x, "sasonr_strict_warning")) {
            w <<- c(w, x$kind)
          }
          invokeRestart("muffleWarning")
        }
      )
    )
    expect_true("domain" %in% w, info = nm)
  }
})

test_that("data errors of direct calls are warnings of class sasonr_data_error", {
  expect_warning(
    v <- sas_fn_sqrt(-1),
    "Invalid argument to function SQRT",
    class = "sasonr_data_error"
  )
  expect_true(is.na(v))
  expect_warning(v <- sas_fn_log(0), class = "sasonr_data_error")
  expect_true(is.na(v))
  # a step exception has no step to stop outside a submission
  expect_error(sas_fn_constant("EXACTINT", 1e300), class = "sasonr_unsupported")
})

test_that("PUT() and INPUT() take a format as text and check it", {
  expect_identical(sas_fn_put(3.14159, "8.2"), "    3.14")
  expect_identical(sas_fn_input("12", "3."), 12)
  expect_error(sas_fn_put(21915, "ddmmyyb10."), class = "sasonr_strict_error")
  expect_error(sas_fn_input("12", "bestd10."), class = "sasonr_strict_error")
  expect_error(sas_fn_putn(21915, "ddmmyyb10."), class = "sasonr_strict_error")
})

test_that("calls inside a submission are not checked twice", {
  res <- sas_run("data a; y = sqrt(-1); z = put(3.14159, 8.2); w = round(2.5); run;")
  expect_true(is.na(res$work$a$y))
  expect_identical(res$work$a$z, "    3.14")
  expect_identical(sum(grepl("Invalid argument to function SQRT", msgs(res))), 1L)
  # options(sasonr.strict = FALSE): the analyzer and the run-time gate of the
  # same call give one warning and one feature in the end-of-submission NOTE
  withr::local_options(sasonr.strict = FALSE)
  w <- character()
  res <- withCallingHandlers(
    sas_run("data a; do i = 1 to 3; y = exp(i); end; run;"),
    sasonr_strict_warning = function(c) {
      w <<- c(w, conditionMessage(c))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(w, 1L)
  expect_identical(sum(grepl("function EXP", msgs(res))), 1L)
})

test_that("a sas_fn_* call in an argument is checked as a call of its own", {
  # strict mode: the inner approximate function fails loud
  expect_error(sas_fn_sqrt(sas_fn_exp(1)), class = "sasonr_strict_error")
  # plain R: the data error of the inner call is one warning
  w <- character()
  v <- withCallingHandlers(
    sas_fn_sqrt(sas_fn_log(-1)),
    sasonr_data_error = function(c) {
      w <<- c(w, conditionMessage(c))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(is.na(v))
  expect_identical(w, "Invalid argument to function LOG(-1).")
  # a hand-written step: the NOTE of the inner call in the log, once
  s <- sas_session()
  sas_data_step(
    s,
    "b",
    \(work) {
      work$b <- tibble::tibble(y = sas_fn_sqrt(sas_fn_log(c(1, -1))))
    },
    .sas_src = sas_src(1L, "data b; y = 1; run;"),
    level = "L3"
  )
  expect_identical(sum(grepl("Invalid argument to function LOG", sas_log(s))), 1L)
  # translated code: as before, one NOTE with its place
  res <- sas_run("data a; y = sqrt(log(-1)); run;")
  expect_identical(
    sum(grepl("Invalid argument to function LOG(-1) at line 1 column 18", msgs(res), fixed = TRUE)),
    1L
  )
})

test_that("%SYSFUNC and PROC SQL calls write their NOTE once", {
  withr::local_options(sasonr.step_notes = TRUE)
  res <- sas_run("%put %sysfunc(mdy(13, 1, 2020));")
  expect_identical(sum(grepl("during %SYSFUNC function execution", msgs(res), fixed = TRUE)), 1L)
  expect_false(any(grepl("Invalid argument to function MDY", msgs(res), fixed = TRUE)))
  # (a call with a NOTE on a row of a PROC SQL query fails loud)
  expect_error(
    sas_run(
      "data a; x = -1; output; x = 4; output; run;
       proc sql; create table b as select mdy(x, 1, 2020) as y from a; quit;",
      on_error = "abort"
    ),
    class = "sasonr_unsupported"
  )
  res <- sas_run(
    "data a; x = 1; run;
     proc sql; create table b as select mdy(13, 1, 2020) as y from a; quit;"
  )
  expect_identical(sum(grepl("Invalid argument to function MDY", msgs(res), fixed = TRUE)), 1L)
  expect_identical(res$work$b$y, NA_real_)
})

test_that("a function that calls another is checked once", {
  n <- 0L
  check <- sasonr.functions:::fn_layer_check
  local_mocked_bindings(
    fn_layer_check = function(...) {
      n <<- n + 1L
      check(...)
    },
    .package = "sasonr.functions"
  )
  expect_identical(sas_fn_putc("ab", "$5."), "ab   ")
  expect_identical(n, 1L)
})

test_that("the cached registry decisions can be reset", {
  sasonr.functions:::fn_layer_reset()
  expect_identical(sas_fn_round(2.5), 3)
  local_mocked_bindings(
    feature_status = function(kind, name) "approximate",
    .package = "sasonr.functions"
  )
  # remembered as passing
  expect_identical(sas_fn_round(2.5), 3)
  sasonr.functions:::fn_layer_reset()
  expect_error(sas_fn_round(2.5), class = "sasonr_strict_error")
  sasonr.functions:::fn_layer_reset()
})

test_that("calls of a hand-written step pass the checker; messages go to the log", {
  s <- sas_session()
  # strict mode: an approximate function fails loud in a step form too
  expect_error(
    sas_data_step(
      s,
      "b",
      \(work) {
        work$b <- tibble::tibble(y = sas_fn_exp(1))
      },
      .sas_src = sas_src(1L, "data b; y = 1; run;"),
      level = "L3"
    ),
    class = "sasonr_strict_error"
  )
  # a data error is a log event of the step, not an R warning
  s <- sas_session()
  expect_no_warning(
    sas_data_step(
      s,
      "b",
      \(work) {
        work$b <- tibble::tibble(y = sas_fn_sqrt(c(4, -1)))
      },
      .sas_src = sas_src(1L, "data b; y = 1; run;"),
      level = "L3"
    )
  )
  expect_identical(sas_work(s)$b$y, c(2, NA))
  expect_identical(sum(grepl("Invalid argument to function SQRT", sas_log(s))), 1L)
})

test_that("a direct call passes the arguments as written to the implementation", {
  impl <- function(nm) sasonr.functions:::fn_layer_impl[[nm]]
  # an empty positional argument and the same argument by name
  expect_identical(sas_fn_collate(48, , 10), "0123456789")
  expect_identical(sas_fn_collate(48, len = 10), "0123456789")
  expect_identical(sas_fn_collate(len = 10, start = 48), "0123456789")
  expect_identical(sas_fn_collate(48, , 10), impl("collate")(48, , 10))
  # named and positional arguments mixed, in any order
  expect_identical(sas_fn_substr(pos = 2, "abcdef"), impl("substr")(pos = 2, "abcdef"))
  expect_identical(sas_fn_substr("abcdef", len = 2, pos = 3), "cd")
  expect_identical(sas_fn_round(unit = 0.1, 2.45), impl("round")(unit = 0.1, 2.45))
  # defaults of omitted arguments
  expect_identical(sas_fn_round(2.5), impl("round")(2.5))
  expect_identical(sas_fn_scan("a b c", 2), impl("scan")("a b c", 2))
  # an omitted argument with a default is missing() in the implementation
  expect_identical(sas_fn_intck("weekday", 21931, 21934), 1)
  # `...`: given directly, forwarded by another function, and with an empty
  # element (an error, as for the implementation)
  expect_identical(sas_fn_cats("a ", " b", "c"), impl("cats")("a ", " b", "c"))
  fwd <- function(...) sas_fn_cats(...)
  expect_identical(fwd("x ", " y"), "xy")
  expect_error(sas_fn_cats("a", , "b"))
  expect_error(impl("cats")("a", , "b"))
  expect_identical(sas_fn_sum(1, NA, 3), impl("sum")(1, NA, 3))
  # each argument is evaluated once
  k <- 0
  arg <- function() {
    k <<- k + 1
    4
  }
  expect_identical(sas_fn_sqrt(arg()), 2)
  expect_identical(k, 1)
})

test_that("UPCASE, LOWCASE and PROPCASE map letters outside ASCII in a UTF-8 session", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))
  e <- "été à l'hôtel"
  expect_equal(sas_fn_upcase(e), "ÉTÉ À L'HÔTEL")
  expect_equal(sas_fn_lowcase("ÉTÉ"), "été")
  expect_equal(sas_fn_propcase(e), "Été À L'hôtel")
  # the other case has a different number of bytes: fails loud
  expect_error(sas_fn_upcase("ı"), class = "sasonr_strict_error")
  # invalid UTF-8 bytes: fails loud
  expect_error(sas_fn_upcase(rawToChar(as.raw(c(0x61, 0xe9)))), class = "sasonr_strict_error")
})

test_that("PROPCASE starts words only after its six default delimiters", {
  expect_equal(sas_fn_propcase("o'brien"), "O'brien")
  expect_equal(sas_fn_propcase("a.b,c;d"), "A.B,c;d")
  expect_equal(sas_fn_propcase("a(b"), "A(B")
  expect_equal(sas_fn_propcase("a)b"), "A)b")
  expect_equal(sas_fn_propcase("a\tb"), "A\tB")
})
