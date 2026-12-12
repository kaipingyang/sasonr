# The one-number branches of the comparisons and of sas_true() (row-wise
# code) give what the general branch gives.

test_that("comparisons of two numbers agree with the general branch", {
  vals <- list(0, -0, 1, -1, 0.5, 1e308, -1e308, 2.5e-308, NA_real_, sas_missing(".A"))
  ops <- list(
    sas_eq = `==`,
    sas_ne = `!=`,
    sas_lt = `<`,
    sas_le = `<=`,
    sas_gt = `>`,
    sas_ge = `>=`
  )
  for (nm in names(ops)) {
    f <- get(nm, asNamespace("sasonr"))
    # every pair: the one-value form, the vector form (general branch) and the
    # sign of sas_cmp(), collected and compared once per operator
    one <- gen <- ref <- numeric()
    lab <- character()
    for (a in vals) {
      for (b in vals) {
        one <- c(one, f(a, b))
        gen <- c(gen, f(c(a, a), c(b, b))[1])
        ref <- c(ref, as.numeric(ops[[nm]](sasonr:::sas_cmp(c(a, a), c(b, b))[1], 0L)))
        lab <- c(lab, paste(format(a), format(b)))
      }
    }
    expect_identical(stats::setNames(one, lab), stats::setNames(gen, lab), info = nm)
    expect_identical(stats::setNames(one, lab), stats::setNames(ref, lab), info = nm)
  }
})

test_that("sas_true() of one number agrees with the general branch", {
  for (x in list(0, -0, 1, -2.5, 1e308, NA_real_, sas_missing(".B"))) {
    expect_identical(sas_true(x), sas_true(c(x, x))[1], info = format(x))
  }
  expect_error(sas_true(4.9e-324), class = "sasonr_unsupported")
})

test_that("the rewritten row loop computes a character literal once", {
  st <- new.env()
  st$readers <- list()
  code <- quote(pdv$flag <- sas_as_char("Y", 3L))
  out <- frame_specialize(code, new.env(), st)
  expect_identical(out, quote(pdv$flag <- "Y  "))
  # a value sas_as_char() refuses stays a call
  code2 <- quote(pdv$flag <- sas_as_char("Y", -1))
  expect_identical(frame_specialize(code2, new.env(), st), code2)
})

test_that("+ - * of one missing number agree with the general branch", {
  # the value of `expr` and the places it records, in a run-time state of its own
  with_rt_places <- function(expr) {
    act <- sasonr:::.active
    old <- act$rt
    rt <- sasonr:::new_rt_state()
    act$rt <- rt
    on.exit(act$rt <- old)
    v <- expr
    list(value = v, places = sasonr:::log_places_save(rt))
  }
  vals <- list(0, -0, 1, 1e-310, NA_real_, sas_missing(".A"), sas_missing("._"))
  for (op in c("+", "-", "*")) {
    for (a in vals) {
      for (b in vals) {
        for (ga in c(FALSE, TRUE)) {
          one <- tryCatch(
            with_rt_places(sas_rt_arith(a, b, op, .at = c(3L, 7L), .gen_a = ga)),
            sasonr_unsupported = function(e) "unsupported"
          )
          gen <- tryCatch(
            with_rt_places(sas_rt_arith(c(a, a), b, op, .at = c(3L, 7L), .gen_a = ga)),
            sasonr_unsupported = function(e) "unsupported"
          )
          info <- paste(format(a), op, format(b), ga)
          if (identical(gen, "unsupported")) {
            expect_identical(one, gen, info = info)
            next
          }
          expect_identical(one$value, gen$value[1], info = info)
          # the vector form counts each place twice
          expect_identical(
            lapply(one$places, function(v) v * 2L),
            gen$places,
            info = info
          )
        }
      }
    }
  }
})

test_that("missing values of the row loop are counted at their places", {
  withr::local_options(sasonr.step_notes = TRUE)
  n <- 3000
  inp <- tibble::tibble(
    x = rep(c(1, NA, 3, NA, NA), length.out = n),
    y = rep(c(NA, 2), length.out = n)
  )
  code <- "data o; set inp;\n  a = x - y;\n  b = x * 2 + y;\nrun;"
  rows <- sas_run(code, work = list(inp = inp), level = "L3")
  auto <- sas_run(code, work = list(inp = inp))
  expect_identical(rows$work$o, auto$work$o)
  expect_identical(rows$log, auto$log)
  l <- as.character(sas_log(rows))
  k <- grep("^NOTE: Missing values were generated", l)
  expect_length(k, 1L)
  expect_match(l[k + 2L], "2400 at 2:9 +1800 at 3:9 +600 at 3:13")
})

test_that("MISSING() of one value in the rewritten loop agrees with sas_f_missing()", {
  f1 <- sasonr:::frame_missing1
  vals <- list(0, -0, 1, NA_real_, sas_missing(".A"), sas_missing("._"), "", "  ", "a")
  for (x in vals) {
    expect_identical(f1(x), sas_f_missing(x), info = format(x))
  }
  expect_error(f1(4.9e-324), class = "sasonr_unsupported")
  st <- new.env()
  st$readers <- list()
  out <- sasonr:::frame_specialize(quote(pdv$m <- sas_f_missing(pdv$x)), new.env(), st)
  expect_identical(out[[3]][[1]], f1)
  inp <- tibble::tibble(x = rep(c(1, NA, 3, NA, 0), length.out = 3000))
  code <- "data o; set inp; retain c; if not missing(c) then k = 1; else k = 2;
    if not missing(x) then c = x; run;"
  rows <- sas_run(code, work = list(inp = inp), level = "L3")
  auto <- sas_run(code, work = list(inp = inp))
  expect_identical(rows$work$o, auto$work$o)
  expect_identical(rows$log, auto$log)
})

test_that("division of one number each agrees with the general branch", {
  with_rt <- function(expr) {
    act <- sasonr:::.active
    old <- act$rt
    rt <- sasonr:::new_rt_state()
    act$rt <- rt
    on.exit(act$rt <- old)
    v <- expr
    list(value = v, err = isTRUE(rt$err), places = sasonr:::log_places_save(rt))
  }
  vals <- list(0, -0, 1, -3, 7, 0.1, 1e308, 1e-307, -1e-300, 1e-310, Inf, NA_real_)
  for (a in vals) {
    for (b in vals) {
      one <- tryCatch(
        with_rt(sas_rt_div(a, b, .at = c(2L, 5L))),
        sasonr_unsupported = function(e) "unsupported"
      )
      gen <- tryCatch(
        with_rt(sas_rt_div(c(a, a), b, .at = c(2L, 5L))),
        sasonr_unsupported = function(e) "unsupported"
      )
      info <- paste(format(a), "/", format(b))
      if (identical(gen, "unsupported")) {
        expect_identical(one, gen, info = info)
        next
      }
      expect_identical(one$value, gen$value[1], info = info)
      expect_identical(one$err, gen$err, info = info)
    }
  }
  expect_identical(sas_rt_div(1, 4), 0.25)
})

test_that("sas_rt_fcall() of one value per argument agrees with the general branch", {
  # the value and whether anything was recorded (a data error, a place)
  with_rt <- function(expr) {
    act <- sasonr:::.active
    old <- act$rt
    rt <- sasonr:::new_rt_state()
    act$rt <- rt
    on.exit(act$rt <- old)
    v <- expr
    list(
      value = v,
      err = isTRUE(rt$err),
      noted = length(rt$notes) > 0L || length(unlist(sasonr:::log_places_save(rt))) > 0L
    )
  }
  ns <- asNamespace("sasonr")
  calls <- list(
    list("mod", 7, 3),
    list("mod", -7, 3),
    list("mod", 7, 0),
    list("mod", 1e300, 3),
    list("mod", 2.5, 0.5),
    list("modz", 7.5, 2),
    list("sqrt", 2),
    list("sqrt", -1),
    list("log", 10),
    list("log", 0),
    list("exp", 1000),
    list("exp", 1),
    list("gcd", 12, 18),
    list("char", "abcdef", 3),
    list("char", "abcdef", 0),
    list("substrn", "abcdef", 2, 3),
    list("substrn", "abcdef", -1, 3),
    list("quote", "a'b"),
    list("sign", -2),
    list("largest", 2, 1, 5, 3),
    list("range", 1, 5, 3),
    list("mdy", 2, 30, 2020),
    list("mdy", 12, 31, 2020)
  )
  for (cl in calls) {
    name <- cl[[1]]
    a <- cl[-1]
    f <- get(paste0("sas_f_", name), ns)
    one <- tryCatch(
      with_rt(rlang::exec(sas_rt_fcall, name, f, !!!a, .at = c(4L, 9L))),
      error = function(e) class(e)[1]
    )
    gen <- tryCatch(
      with_rt(rlang::exec(sas_rt_fcall, name, f, !!!lapply(a, rep, 2L), .at = c(4L, 9L))),
      error = function(e) class(e)[1]
    )
    info <- paste(name, paste(format(a), collapse = ", "))
    if (is.character(gen) && length(gen) == 1L && !is.list(gen)) {
      expect_identical(one, gen, info = info)
      next
    }
    expect_identical(one$value, gen$value[1], info = info)
    expect_identical(one$err, gen$err, info = info)
    expect_identical(one$noted, gen$noted, info = info)
  }
  expect_identical(sas_rt_fcall("mod", sas_f_mod, 7, 3, .at = c(1L, 1L)), 1)
})

test_that("dom_or() of one code each gives the first code that is not ok", {
  dom_or <- sasonr:::dom_or
  expect_identical(dom_or(), "ok")
  expect_identical(dom_or("ok", "ok"), "ok")
  expect_identical(dom_or("ok", "math"), "math")
  expect_identical(dom_or("inv", "math"), "inv")
  expect_identical(dom_or("ok", NA_character_, "inv"), NA_character_)
  # vectors: row by row, as before
  expect_identical(dom_or(c("ok", "inv"), "math"), c("math", "inv"))
})

