# Evaluation on the distinct argument values (R/fn_dedupe.R): the same result,
# conditions and run-time records as the call on all rows.

# `f()` with the distinct-row evaluation on and off: value or error, the
# warnings and, with a session `s`, the run-time state left.
dd_both <- function(f, s = NULL) {
  one <- function(min_n) {
    old <- fn_dd_cfg$min_n
    fn_dd_cfg$min_n <- min_n
    on.exit(fn_dd_cfg$min_n <- old, add = TRUE)
    if (!is.null(s)) {
      s$rt <- new_rt_state()
      old_s <- sas_rt_active(s)
      on.exit(sas_rt_active(old_s), add = TRUE)
    }
    warns <- character()
    v <- withCallingHandlers(
      tryCatch(f(), error = function(e) list(error = conditionMessage(e))),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    st <- if (!is.null(s)) {
      l <- as.list(s$rt, all.names = TRUE)
      l[sort(names(l))]
    }
    list(value = v, warnings = warns, rt = st)
  }
  list(on = one(2048L), off = one(Inf))
}

expect_dd_same <- function(f, s = NULL) {
  r <- dd_both(f, s)
  expect_identical(r$on, r$off)
  invisible(r$on)
}

test_that("long calls with few distinct rows give the result of the call on all rows", {
  set.seed(11)
  n <- 3000
  num <- sample(
    c(21900, 22000.5, NA, sas_missing(".A"), sas_missing("._"), -0, 0, 1e15, -3.25),
    n,
    TRUE
  )
  chr <- sample(c("abc", " x ", NA, "", "Visit 1", "it's"), n, TRUE)
  enc <- c("caf\u00e9", iconv("caf\u00e9", "UTF-8", "latin1"))
  k <- sample(-2:2, n, TRUE)
  fmts <- sample(c("date9.", "8.2"), n, TRUE)
  dtxt <- sample(c("01JAN2020", "15MAR2021"), n, TRUE)
  encs <- sample(enc, n, TRUE)
  s <- sas_session()
  for (sess in list(NULL, s)) {
    expect_dd_same(function() sas_fn_put(num, "date9."), sess)
    expect_dd_same(function() sas_fn_put(num, "best12."), sess)
    expect_dd_same(function() sas_fn_putn(num, fmts), sess)
    expect_dd_same(function() sas_fn_year(num), sess)
    expect_dd_same(function() sas_fn_intnx("month", num, k, "e"), sess)
    expect_dd_same(function() sas_fn_intck("week", num, num + 9), sess)
    expect_dd_same(function() sas_fn_sum(num, 1, k), sess)
    expect_dd_same(function() sas_fn_round(num, 0.1), sess)
    expect_dd_same(function() sas_fn_upcase(chr), sess)
    expect_dd_same(function() sas_fn_substr(chr, 2, 2), sess)
    expect_dd_same(function() sas_fn_catx("-", chr, k), sess)
    expect_dd_same(function() sas_fn_scan(chr, 1), sess)
    expect_dd_same(
      function() sas_fn_input(dtxt, "date9."),
      sess
    )
    expect_dd_same(function() sas_fn_ordinal(2, num, k, 1), sess)
    expect_dd_same(function() sas_fn_length(encs), sess)
  }
  # the bits of a number decide: -0 and 0, special missing values stay apart
  x <- rep(c(-0, 0, sas_missing(".A"), sas_missing(".B"), NA), length.out = n)
  expect_dd_same(function() sas_fn_coalesce(x, x))
  # encodings of the same text stay apart
  y <- rep(enc, length.out = n)
  r <- expect_dd_same(function() sas_fn_left(y))
  expect_identical(r$value, sas_fn_left(y[1:2])[rep_len(1:2, n)])
})

test_that("a call with data errors runs on all rows", {
  n <- 3000
  x <- rep(c(-1, 4, 9, NA), length.out = n)
  s <- sas_session()
  r <- expect_dd_same(function() sas_fn_sqrt(x), s)
  expect_true(r$rt$err)
  expect_true(length(r$rt$notes) >= 1L)
  r <- expect_dd_same(function() sas_fn_sqrt(x))
  expect_true(length(r$warnings) > 0)
  bad <- rep(c("01JAN2020", "x"), length.out = n)
  expect_dd_same(function() sas_fn_input(bad, "date9."), s)
  expect_dd_same(function() sas_fn_intnx("foo", x, 1), s)
  # translated code: sas_rt_fcall() with the wrapper
  expect_dd_same(function() sas_rt_fcall("sqrt", sas_fn_sqrt, x, .at = c(3L, 7L)), s)
  expect_dd_same(function() sas_rt_fcall("mod", sas_fn_mod, x, 0, .at = c(3L, 7L)), s)
  r <- expect_dd_same(
    function() sas_rt_fcall("mod", sas_fn_mod, rep(c(7, 8), n / 2), 3, .at = c(3L, 7L)),
    s
  )
  expect_identical(r$value, rep(c(1, 2), n / 2))
  # a call that fails loud fails the same way
  expect_dd_same(function() sas_fn_upcase(rep(c("a", "\u00e9"), n / 2)), s)
})

test_that("only pure functions of long calls with few distinct rows are evaluated so", {
  n <- 4096L
  seen <- integer()
  old <- fn_layer_impl$upcase
  on.exit(assign("upcase", old, envir = fn_layer_impl))
  assign(
    "upcase",
    function(...) {
      seen <<- c(seen, length(..1))
      old(...)
    },
    envir = fn_layer_impl
  )
  x <- rep(c("a", "b", "c", "d"), length.out = n)
  expect_identical(sas_fn_upcase(x), toupper(x))
  expect_identical(seen, 4L)
  seen <- integer()
  sas_fn_upcase(x[1:100])
  expect_identical(seen, 100L)
  # too many distinct rows
  seen <- integer()
  sas_fn_upcase(as.character(seq_len(n)))
  expect_identical(seen, n)
  # options(sasonr.strict = FALSE): as it is
  seen <- integer()
  withr::with_options(list(sasonr.strict = FALSE), sas_fn_upcase(x))
  expect_identical(seen, n)
  expect_false("lag" %in% fn_dd_pure)
  expect_false("today" %in% fn_dd_pure)
  expect_true(all(fn_dd_pure %in% names(fn_layer_info)))
})

test_that("the distinct rows are found in linear time", {
  skip_if_not_perf()
  key_time <- function(n) {
    x <- rep(c(21900, 22000, 22100), length.out = n)
    system.time(
      for (i in 1:5) {
        sas_fn_year(x)
      }
    )[["elapsed"]]
  }
  key_time(1e4)
  # the faster of two runs (noise of a shared machine)
  t1 <- min(key_time(5e4), key_time(5e4))
  t2 <- min(key_time(4e5), key_time(4e5))
  # 8 times the rows: far below 64 times the time
  expect_lt(t2, max(t1, 0.02) * 40)
})

test_that("text marked bytes leaves the call as it is", {
  b <- rep(c("abc", "d\xc3\xa9"), 2000)
  Encoding(b) <- "bytes"
  x <- c(b, rep("xé", 4000))
  r <- expect_dd_same(function() sas_fn_length(x))
  expect_length(r$value, 8000L)
  # the NOTE texts of many rows (note_invalid_rows()) too
  wrap <- function(v) paste0("<", v, ">")
  expect_identical(fn_dd_map(x, wrap), wrap(x))
})
