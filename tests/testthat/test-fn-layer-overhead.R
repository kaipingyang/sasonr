# The fixed cost per call of the function layer (R/zzz_fn_layer.R,
# sas_rt_fcall() in R/fn_policy.R): the same values, conditions, data errors
# and log records as the previous sas_rt_fcall() (helper-fn-layer-previous.R).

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
  out$flag <- .active$fn_layer
  out
}

fl_args <- list(
  list(1),
  list(NA_real_),
  list(sas_missing(".A")),
  list(-1),
  list(0),
  list(0.5),
  list(1e300),
  list(1, 2),
  list(10, 0),
  list(c(1, NA, -1, 0), 2),
  list(1, 2, 3),
  list(13, 1, 2020),
  list(2, 30, 2020),
  list("abc"),
  list("abc", 2),
  list("abcdef", 2, 3),
  list("abc", -1, 2),
  list(c("abc", "\u00e9t\u00e9", NA), 1),
  list("a", 1e15),
  list("abcb", "b", "i", 2),
  list(c(4, -1, NA, 9)),
  list(numeric()),
  list(character())
)

test_that("sas_rt_fcall() gives the values, conditions and records of the previous version", {
  names <- sort(names(fn_policy))
  s <- sas_session()
  n <- 0L
  for (name in names) {
    wrapper <- get0(paste0("sas_f_", name), envir = asNamespace("sasonr"))
    impl <- fn_layer_impl[[name]]
    if (is.null(impl)) {
      next
    }
    for (a in fl_args) {
      for (strict in c(TRUE, FALSE)) {
        for (sess in list(s, NULL)) {
          for (exact in c(TRUE, FALSE)) {
            for (f in list(wrapper, impl)) {
              info <- paste(name, deparse(a), strict, is.null(sess), exact)
              fn_layer_reset()
              new <- fl_run(sas_rt_fcall, name, f, a, c(3L, 7L), exact, strict, sess)
              fn_layer_reset()
              old <- fl_run(prev_sas_rt_fcall, name, f, a, c(3L, 7L), exact, strict, sess)
              expect_identical(new, old, info = info)
              n <- n + 1L
            }
          }
        }
      }
    }
  }
  expect_gt(n, 1000L)
})

test_that("the domain of the case functions marks only values outside ASCII", {
  prev_case_wide <- function(x) grepl("[^\\x01-\\x7f]", x, perl = TRUE, useBytes = TRUE)
  x <- c("abc", "", NA, "\u00e9", "A\u00df", " ", "x\u4e2d")
  for (v in c(as.list(x), list(x, character()))) {
    expect_identical(chr_wide(v), prev_case_wide(v))
    d <- case_dom(list(v))
    expect_identical(d == "ok", !prev_case_wide(v) | d == "ok")
    expect_identical(length(d), length(v))
  }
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

test_that("a run-time state of a direct call is a fresh new_rt_state()", {
  a <- fn_layer_new_rt()
  b <- new_rt_state()
  la <- as.list(a, all.names = TRUE)
  lb <- as.list(b, all.names = TRUE)
  expect_identical(la[sort(names(la))], lb[sort(names(lb))])
  a$notes <- "x"
  a$prx <- list(1)
  c2 <- fn_layer_new_rt()
  expect_identical(c2$notes, character())
  expect_identical(c2$prx, list())
  expect_false(identical(a, c2))
})

test_that("direct calls keep their data errors apart", {
  w <- character()
  withCallingHandlers(
    {
      v1 <- sas_f_mod(10, 0)
      v2 <- sas_f_mod(10, 3)
      v3 <- sas_f_sqrt(-1)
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
  expect_silent(sas_f_sum(1, NA, 3))
  expect_silent(sas_f_upcase("abc"))
})

test_that("a step exception in a direct call fails loud as unsupported", {
  f <- function(x) sas_step_exception(c(1L, 1L))
  ns <- environment(sas_f_mod)
  rt <- fn_layer_new_rt()
  expect_error(
    fn_layer_direct("mod", rt, f(1)),
    "MOD with these arguments outside a DATA step",
    class = "sasonr_unsupported"
  )
})

test_that("a format given as text is parsed once and gives the same result", {
  fn_layer_reset()
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], NULL)
  v1 <- sas_f_put(3.14159, "8.2")
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], sas_fmt_text("8.2"))
  v2 <- sas_f_put(3.14159, "8.2")
  expect_identical(v1, v2)
  expect_identical(v1, sas_f_put(3.14159, sas_fmt_text("8.2")))
  expect_identical(sas_f_input("12.5", "8."), 12.5)
  expect_error(sas_f_put(1, "nosuch8."), class = "sasonr_unsupported")
  expect_error(sas_f_put(1, "nosuch8."), class = "sasonr_unsupported")
  fn_layer_reset()
  expect_identical(fn_layer_ok$fmt_text[["8.2"]], NULL)
})

test_that("policy functions called directly and in a session keep omitted arguments", {
  expect_identical(sas_f_substrn("abcdef", 2), "bcdef")
  expect_identical(sas_f_substrn("abcdef", 2, 3), "bcd")
  expect_identical(sas_f_find("abcb", "b", 3), 4)
  expect_identical(sas_f_upcase(sas_f_substrn("abc", 1, 2)), "AB")
  s <- sas_session()
  old <- sas_rt_active(s)
  on.exit(sas_rt_active(old), add = TRUE)
  expect_identical(sas_f_substrn("abcdef", 2), "bcdef")
  expect_identical(sas_f_mod(10, 0), NA_real_)
  expect_identical(sas_rt_fcall("mod", sas_f_mod, 10, 3, .at = c(1L, 1L)), 1)
  expect_null(.active$fn_layer)
})

test_that("values outside ASCII still pass the byte checks", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]))
  expect_identical(sas_f_upcase("\u00e9t\u00e9 \u00df"), "\u00c9T\u00c9 \u00df")
  expect_error(sas_f_reverse("\u00e9"), class = "sasonr_unsupported")
  withr::local_options(sasonr.strict = FALSE)
  expect_identical(sas_f_upcase("abc"), "ABC")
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
