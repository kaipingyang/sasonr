# The one-number branches of the comparisons and of sas_true() (row-wise
# code) give what the general branch gives.

test_that("comparisons of two numbers agree with the general branch", {
  vals <- list(0, -0, 1, -1, 0.5, 1e308, -1e308, 2.5e-308, NA_real_, sas_na(".A"))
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
    n_pairs <- length(vals)^2L
    one <- gen <- ref <- numeric(n_pairs)
    lab <- character(n_pairs)
    i <- 0L
    for (a in vals) {
      for (b in vals) {
        i <- i + 1L
        one[[i]] <- f(a, b)
        gen[[i]] <- f(c(a, a), c(b, b))[1]
        ref[[i]] <- as.numeric(ops[[nm]](sasonr.functions:::sas_cmp(c(a, a), c(b, b))[1], 0L))
        lab[[i]] <- paste(format(a), format(b))
      }
    }
    expect_identical(stats::setNames(one, lab), stats::setNames(gen, lab), info = nm)
    expect_identical(stats::setNames(one, lab), stats::setNames(ref, lab), info = nm)
  }
})

test_that("sas_true() of one number agrees with the general branch", {
  for (x in list(0, -0, 1, -2.5, 1e308, NA_real_, sas_na(".B"))) {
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
  vals <- list(0, -0, 1, 1e-310, NA_real_, sas_na(".A"), sas_na("._"))
  for (op in c("+", "-", "*")) {
    op_fun <- switch(op, "+" = sas_add, "-" = sas_sub, "*" = sas_mul)
    for (a in vals) {
      for (b in vals) {
        for (ga in c(FALSE, TRUE)) {
          one <- tryCatch(
            with_rt_places(op_fun(a, b, .at = c(3L, 7L), .gen_a = ga)),
            sasonr_unsupported = function(e) "unsupported"
          )
          gen <- tryCatch(
            with_rt_places(op_fun(c(a, a), b, .at = c(3L, 7L), .gen_a = ga)),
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

test_that("MISSING() of one value in the rewritten loop agrees with sas_fn_missing()", {
  f1 <- sasonr:::frame_missing1
  vals <- list(0, -0, 1, NA_real_, sas_na(".A"), sas_na("._"), "", "  ", "a")
  for (x in vals) {
    expect_identical(f1(x), sas_fn_missing(x), info = format(x))
  }
  expect_error(f1(4.9e-324), class = "sasonr_unsupported")
  st <- new.env()
  st$readers <- list()
  out <- sasonr:::frame_specialize(quote(pdv$m <- sas_fn_missing(pdv$x)), new.env(), st)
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
        with_rt(sas_div(a, b, .at = c(2L, 5L))),
        sasonr_unsupported = function(e) "unsupported"
      )
      gen <- tryCatch(
        with_rt(sas_div(c(a, a), b, .at = c(2L, 5L))),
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
  expect_identical(sas_div(1, 4), 0.25)
})

test_that("fn_call() of one value per argument agrees with the general branch", {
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
    f <- get(paste0("sas_fn_", name), ns)
    one <- tryCatch(
      with_rt(rlang::exec(fn_call, name, f, !!!a, .at = c(4L, 9L))),
      error = function(e) class(e)[1]
    )
    gen <- tryCatch(
      with_rt(rlang::exec(fn_call, name, f, !!!lapply(a, rep, 2L), .at = c(4L, 9L))),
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
  expect_identical(fn_call("mod", sas_fn_mod, 7, 3, .at = c(1L, 1L)), 1)
})

test_that("dom_or() of one code each gives the first code that is not ok", {
  dom_or <- sasonr.functions:::dom_or
  expect_identical(dom_or(), "ok")
  expect_identical(dom_or("ok", "ok"), "ok")
  expect_identical(dom_or("ok", "math"), "math")
  expect_identical(dom_or("inv", "math"), "inv")
  expect_identical(dom_or("ok", NA_character_, "inv"), NA_character_)
  # vectors: row by row, as before
  expect_identical(dom_or(c("ok", "inv"), "math"), c("math", "inv"))
})

test_that("a row loop with a long DO loop of constant bounds is compiled", {
  loop_work <- sasonr:::loop_work
  code <- quote(
    repeat {
      sas_rt_iter_begin(.st)
      pdv$i <- 1
      while (sas_rt_do_test(pdv$i, 30000, 1)) {
        pdv$j <- 1
        while (sas_rt_do_test(pdv$j, 4, 2)) {
          pdv$j <- pdv$j + 2
        }
        pdv$i <- pdv$i + 1
      }
      if (sas_rt_iter_end(.st)) break
    }
  )
  expect_identical(loop_work(code, 1), 60000)
  expect_identical(loop_work(code, 3), 180000)
  # other bounds count once
  code2 <- quote(
    repeat {
      while (sas_rt_do_test(pdv$i, pdv$n, 1)) {
        pdv$i <- pdv$i + 1
      }
    }
  )
  expect_identical(loop_work(code2, 10), 10)
  # the step runs compiled with the same result
  compiled <- 0L
  compile <- compiler::compile
  local_mocked_bindings(
    compile = function(...) {
      compiled <<- compiled + 1L
      compile(...)
    },
    .package = "compiler"
  )
  r <- sas_run(
    "data o; do i = 1 to 2100; x = mod(i, 7) / 2; if x > 1 then output; end; run;",
    level = "L3"
  )
  expect_gt(compiled, 0L)
  expect_identical(nrow(r$work$o), 1200L)
  expect_identical(r$work$o$x[1:3], c(1.5, 2, 2.5))
})

test_that("a row-by-row DO loop with function calls takes time linear in its iterations", {
  skip_if_not_perf()
  code <- function(n) {
    sprintf(
      "data o; length c $8; do i = 1 to %d; x = mod(i, 7) / 3; c = substr('abcdef', 2, 3); output; end; run;",
      n
    )
  }
  t <- function(n) {
    invisible(sas_run(code(n), level = "L3"))
    min(replicate(2, system.time(sas_run(code(n), level = "L3"))[["elapsed"]]))
  }
  t1 <- t(250)
  t2 <- t(1000)
  # 4 times the iterations: far below 16 times the time
  expect_lt(t2 / max(t1, 0.01), 10)
})

test_that("ROUND of one number agrees with the general branch", {
  rf <- sasonr.functions:::round_family
  set.seed(20261212)
  xs <- c(
    0,
    -0,
    1,
    -1,
    0.5,
    -0.5,
    2.5,
    -2.5,
    1.005,
    0.285,
    1.0049999999999999,
    0.125,
    1234.5678,
    -1234.5678,
    123456789012.5,
    1e15 + 2,
    4503599627370495.5,
    1e300,
    -1e-320,
    5e-324,
    Inf,
    -Inf,
    round(stats::runif(150, -1e6, 1e6), sample(0:8, 150, TRUE)),
    stats::runif(50, -1, 1)
  )
  units <- c(1, 0.1, 0.01, 0.001, 1e-10, 10, 100, 1e10, 0.5, 0.25, 1 / 3, 0.07, 3)
  # every pair checked, the pairs that differ collected and reported once per
  # unit (one expectation per value made this the slowest block of the file)
  for (u in units) {
    same <- vapply(
      xs,
      function(x) {
        one <- tryCatch(rf(x, u, "round", "round"), error = function(e) class(e)[1])
        gen <- tryCatch(rf(c(x, x), u, "round", "round")[1], error = function(e) class(e)[1])
        identical(one, gen, num.eq = FALSE)
      },
      NA
    )
    expect_identical(
      format(xs[!same], digits = 17),
      character(),
      info = paste("unit", u)
    )
  }
  expect_identical(sas_fn_round(2.345, 0.01), 2.35)
})

test_that("the standard numeric read of one field agrees with the general branch", {
  rd <- sasonr.functions:::read_std_num_vec
  fields <- c(
    "12345",
    "  12.5 ",
    "-1e5",
    "1d3",
    "1D-2",
    ".5",
    "5.",
    "+.5e-3",
    "-0",
    "0",
    "1e-310",
    "1e400",
    "123",
    "abc",
    ".",
    "",
    "   ",
    ".A",
    "._",
    ".a",
    "1 2",
    "1e",
    "--1",
    NA
  )
  for (d in c(NA, 0L, 2L)) {
    for (s in fields) {
      one <- rd(s, d)
      gen <- rd(c(s, s), d)
      info <- paste(s, d)
      expect_true(identical(one$v, gen$v[1], num.eq = FALSE), info = info)
      expect_identical(one$ok, gen$ok[1], info = info)
    }
  }
  expect_identical(sas_fn_input("  12.5", "8."), 12.5)
  expect_identical(sas_fn_input("125", "8.2"), 1.25)
})

test_that("do_iterations() counts from a constant start", {
  di <- sasonr:::do_iterations
  cond <- quote(sas_rt_do_test(pdv$i, 10, 2))
  expect_identical(di(cond), 5)
  expect_identical(di(cond, quote(pdv$i <- 1)), 5)
  expect_identical(di(cond, quote(pdv$i <- 11)), 0)
  expect_identical(di(cond, quote(pdv$k <- 11)), 5)
  expect_identical(di(quote(sas_rt_do_test(pdv$i, 4, 2)), quote(pdv$i <- 1)), 2)
})
