# The function layer (R/zzz_fn_layer.R, sas_rt_fcall() in R/fn_policy.R):
# values, conditions, data errors and log records of direct calls and of
# calls in a step.

# One call with a fresh run-time state of the session `s` (or in plain R when
# `s` is NULL): its value or condition, the warnings it gave and the run-time
# state it left.
fl_run <- function(call_fn, name, f, args, at, exact, strict, s) {
  withr::local_options(sasonr.strict = strict, rlib_warning_verbosity = "verbose")
  if (!is.null(s)) {
    s$rt <- new_rt_state()
    old <- sas_rt_active(s)
    on.exit(sas_rt_active(old), add = TRUE)
  }
  warns <- character()
  out <- withCallingHandlers(
    tryCatch(
      list(value = rlang::exec(call_fn, name, f, !!!args, .at = at, .exact = exact)),
      error = function(e) list(error = class(e), message = conditionMessage(e))
    ),
    warning = function(w) {
      warns <<- c(warns, paste(class(w)[1], conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  out$warnings <- warns
  if (!is.null(s)) {
    st <- as.list(s$rt, all.names = TRUE)
    out$rt <- st[sort(names(st))]
  }
  out$flag <- .fn_state$fn_layer
  out
}

test_that("sas_rt_fcall() gives values and data errors", {
  s <- sas_session()
  call <- function(name, args, exact = TRUE, strict = TRUE, sess = s) {
    f <- get(paste0("sas_fn_", name), envir = asNamespace("sasonr"))
    fl_run(sas_rt_fcall, name, f, args, c(3L, 7L), exact, strict, sess)
  }
  for (sess in list(s, NULL)) {
    r <- call("substrn", list("abcdef", 2, 3), sess = sess)
    expect_identical(r$value, "bcd")
    expect_identical(r$warnings, character())
    r <- call("mod", list(c(10, 10, NA), c(3, 0, 2)), sess = sess)
    expect_identical(r$value, c(1, NA, NA))
    r <- call("sqrt", list(c(4, -1, NA)), sess = sess)
    expect_identical(r$value, c(2, NA, NA))
    r <- call("mdy", list(13, 1, 2020), sess = sess)
    expect_identical(r$value, NA_real_)
    r <- call("upcase", list(character()), sess = sess)
    expect_identical(r$value, character())
    r <- call("find", list("abcb", "b", "i", 2), sess = sess)
    expect_identical(r$value, 2)
  }
  # a data error in a session: a record of the step, no warning
  r <- call("sqrt", list(-1))
  expect_identical(r$warnings, character())
  expect_true(length(unlist(r$rt)) > 0)
})

test_that("fn_call() and sas_rt_fcall() agree over the registry sample", {
  s <- sas_session()
  f <- function(name) get(paste0("sas_fn_", name), envir = asNamespace("sasonr"))
  cases <- list(
    list("upcase", list("ab")),
    list("mod", list(c(10, 10, NA), c(3, 0, 2))),
    list("substrn", list("abcdef", 2, 3)),
    list("mdy", list(13, 1, 2020)),
    list("find", list("abcb", "b", "i", 2)),
    list("sum", list(c(1, NA, 2), c(2, 3, NA)))
  )
  for (case in cases) {
    name <- case[[1]]
    args <- case[[2]]
    for (exact in c(TRUE, FALSE)) {
      for (strict in c(TRUE, FALSE)) {
        old <- fl_run(sas_rt_fcall, name, f(name), args, c(3L, 7L), exact, strict, s)
        new <- fl_run(fn_call, name, f(name), args, c(3L, 7L), exact, strict, s)
        expect_identical(new, old, info = paste(name, exact, strict))
      }
    }
  }
})

test_that("fn_call() forwards a named implementation option", {
  s <- sas_session()
  d <- as.numeric(as.Date(c("2020-01-01", "2021-01-01")))
  args <- list(d[[1]], d[[2]], "AGE", .whole = TRUE)
  old <- fl_run(sas_rt_fcall, "yrdif", sas_fn_yrdif, args, c(1L, 1L), TRUE, TRUE, s)
  new <- fl_run(fn_call, "yrdif", sas_fn_yrdif, args, c(1L, 1L), TRUE, TRUE, s)
  expect_identical(new, old)
})

test_that("the domain of the case functions marks only values outside ASCII", {
  x <- c("abc", "", NA, "\u00e9", "A\u00df", " ", "x\u4e2d")
  wide <- c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE)
  expect_identical(chr_wide(x), wide)
  expect_identical(chr_wide(character()), logical())
  d <- case_dom(list(x))
  expect_length(d, length(x))
  expect_true(all(d[!wide] == "ok"))
  expect_identical(case_dom(list(c("a", NA))), c("ok", "ok"))
})

test_that("the SAS arguments of a policy call are taken by position", {
  ns <- asNamespace("sasonr")
  set.seed(7)
  for (name in names(fn_policy)) {
    info <- fn_layer_info[[name]]
    if (is.null(info)) {
      next
    }
    for (r in 1:6) {
      given <- sample(c(TRUE, FALSE), length(info$fml), replace = TRUE)
      given[info$dots] <- r %% 2 == 0
      vals <- lapply(seq_along(info$fml), function(i) {
        if (info$dots[i]) {
          if (given[i]) list(1, "a") else list()
        } else if (given[i]) {
          i
        } else {
          NULL
        }
      })
      expect_identical(
        fn_layer_args(info, vals, given),
        fn_layer_positional(info$fml, vals, given),
        info = name
      )
    }
  }
})

test_that("a direct call gets a fresh state of the default diagnostics sink", {
  expect_null(sas_rt_active())
  expect_identical(.fn_sink$error, fn_sink_default$error)
  a <- .fn_sink$state_new()
  a$notes <- "x"
  b <- .fn_sink$state_new()
  expect_identical(b$notes, character())
  expect_false(b$err)
  expect_false(identical(a, b))
})

test_that("binding a session installs the engine's sink, unbinding the default", {
  s <- SasSession$new()
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old))
  expect_identical(.fn_sink$error, rt_error)
  expect_identical(.fn_sink$state(), s$rt)
  sas_rt_active(NULL)
  expect_identical(.fn_sink$error, fn_sink_default$error)
})

test_that("direct calls keep their data errors apart", {
  w <- character()
  withCallingHandlers(
    {
      v1 <- sas_fn_mod(10, 0)
      v2 <- sas_fn_mod(10, 3)
      v3 <- sas_fn_sqrt(-1)
    },
    sasonr_data_error = function(e) {
      w <<- c(w, conditionMessage(e))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(c(v1, v2, v3), c(NA_real_, 1, NA_real_))
  expect_length(w, 2L)
  expect_match(w[1], "Mathematical operations could not be performed")
  expect_match(w[2], "SQRT")
  expect_silent(sas_fn_sum(1, NA, 3))
  expect_silent(sas_fn_upcase("abc"))
})

test_that("a step exception in a direct call fails loud as unsupported", {
  f <- function(x) sas_step_exception(c(1L, 1L))
  ns <- environment(sas_fn_mod)
  rt <- .fn_sink$state_new()
  expect_error(
    fn_layer_direct("mod", rt, f(1)),
    "MOD with these arguments outside a DATA step",
    class = "sasonr_unsupported"
  )
})

test_that("a format given as text is parsed once and gives the same result", {
  fn_layer_reset()
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], NULL)
  v1 <- sas_fn_put(3.14159, "8.2")
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], sas_fmt_text("8.2"))
  v2 <- sas_fn_put(3.14159, "8.2")
  expect_identical(v1, v2)
  expect_identical(v1, sas_fn_put(3.14159, sas_fmt_text("8.2")))
  expect_identical(sas_fn_input("12.5", "8."), 12.5)
  expect_error(sas_fn_put(1, "nosuch8."), class = "sasonr_unsupported")
  expect_error(sas_fn_put(1, "nosuch8."), class = "sasonr_unsupported")
  fn_layer_reset()
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], NULL)
})

test_that("policy functions called directly and in a session keep omitted arguments", {
  expect_identical(sas_fn_substrn("abcdef", 2), "bcdef")
  expect_identical(sas_fn_substrn("abcdef", 2, 3), "bcd")
  expect_identical(sas_fn_find("abcb", "b", 3), 4)
  expect_identical(sas_fn_upcase(sas_fn_substrn("abc", 1, 2)), "AB")
  s <- sas_session()
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old), add = TRUE)
  expect_identical(sas_fn_substrn("abcdef", 2), "bcdef")
  expect_identical(sas_fn_mod(10, 0), NA_real_)
  expect_identical(sas_rt_fcall("mod", sas_fn_mod, 10, 3, .at = c(1L, 1L)), 1)
  expect_null(.fn_state$fn_layer)
})

test_that("values outside ASCII still pass the byte checks", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))
  expect_identical(sas_fn_upcase("\u00e9t\u00e9 \u00df"), "\u00c9T\u00c9 \u00df")
  expect_error(sas_fn_reverse("\u00e9"), class = "sasonr_unsupported")
  withr::local_options(sasonr.strict = FALSE)
  expect_identical(sas_fn_upcase("abc"), "ABC")
})

test_that("data errors of policy functions are written once in a submission", {
  # the step NOTEs (the test run turns them off, setup-options.R)
  withr::local_options(sasonr.step_notes = TRUE)
  res <- sas_run(
    "data a; x = mod(10, 0); y = sqrt(-1); z = upcase('ab'); w = substrn('abc', 2); run;"
  )
  log <- res$log
  expect_identical(
    sum(grepl("Invalid argument to function SQRT(-1) at line 1 column 29.", log, fixed = TRUE)),
    1L
  )
  expect_true(any(grepl("x=. y=. z=AB w=bc _ERROR_=1 _N_=1", log, fixed = TRUE)))
  # the places of the mathematical-operations NOTE (the line may wrap)
  places <- paste(log, collapse = " ")
  expect_true(grepl("1 at 1:13", places, fixed = TRUE))
  expect_true(grepl("1 at 1:29", places, fixed = TRUE))
})

test_that("one-value calls skip has_subnormal() and keep the NOTEs and _ERROR_", {
  n_sub <- 0L
  local_mocked_bindings(has_subnormal = function(x) {
    n_sub <<- n_sub + 1L
    FALSE
  })
  expect_identical(sas_rt_fcall("mod", sas_fn_mod, 10, 3, .at = c(1L, 1L)), 1)
  expect_identical(n_sub, 0L)
  withr::local_options(sasonr.step_notes = TRUE)
  res <- sas_run(
    "data a; r1 = mod(10, 0); e1 = _error_; _error_ = 0;
  r2 = mod(1e300, 3); e2 = _error_; _error_ = 0;
  r3 = mod(5, .); e3 = _error_; run;"
  )
  a <- res$work$a
  expect_identical(c(a$r1, a$r2, a$r3), rep(NA_real_, 3))
  expect_identical(c(a$e1, a$e2, a$e3), c(1, 1, 0))
  log <- paste(res$log, collapse = " ")
  expect_true(grepl(
    "NOTE: Invalid argument to function MOD(1E300,3) at line 2 column",
    log,
    fixed = TRUE
  ))
  expect_true(grepl("Mathematical operations could not be performed", log, fixed = TRUE))
  expect_true(grepl("Missing values were generated", log, fixed = TRUE))
})

test_that("a one-value argument below the smallest normal number still fails loud", {
  expect_error(sas_fn_mod(1e-310, 3), class = "sasonr_unsupported")
  expect_error(sas_fn_sqrt(1e-310), class = "sasonr_unsupported")
})
