# Deep arithmetic: a generated expression deeper than R's parser stack is
# evaluated through temporary columns, which never enter the output.

deep_prog <- function(n, prefix = "data a; x = ", suffix = "; run;") {
  paste0(prefix, paste(rep("1", n), collapse = " + "), suffix)
}

test_that("deep arithmetic uses intermediate columns only above the limit", {
  below <- as.character(sas_script(sas_translate(deep_prog(40))))
  above <- as.character(sas_script(sas_translate(deep_prog(41))))
  expect_false(any(grepl("\\.t[0-9]+ =", below)))
  expect_true(any(grepl("\\.t[0-9]+ =", above)))
  expect_false(inherits(try(parse(text = above), silent = TRUE), "try-error"))
})

test_that("a deep arithmetic script matches sas_run()", {
  prog <- deep_prog(60)
  txt <- as.character(sas_script(sas_translate(prog)))
  r <- sas_run(prog)
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt), env))
  expect_identical(sas_work(env$s)$a$x, r$work$a$x)
  expect_identical(sas_work(env$s)$a$x, 60)
})

test_that("deep arithmetic inside an IF branch stays parseable", {
  prog <- paste0(
    "data a; x = 1; if 1 then x = ",
    paste(rep("1", 50), collapse = " + "),
    "; run;"
  )
  txt <- as.character(sas_script(sas_translate(prog)))
  expect_false(inherits(try(parse(text = txt), silent = TRUE), "try-error"))
  r <- sas_run(prog)
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt), env))
  expect_identical(sas_work(env$s)$a$x, r$work$a$x)
})

test_that("deep arithmetic in an IF branch does not evaluate rows outside it", {
  expr <- paste(c("x / 0", rep("x", 49)), collapse = " + ")
  prog <- paste0("data a; x = 1; if _n_ = 2 then x = ", expr, "; run;")
  txt <- as.character(sas_script(sas_translate(prog)))
  r <- sas_run(prog)
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt), env))
  expect_identical(sas_work(env$s)$a$x, r$work$a$x)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(r, echo = FALSE))
  )
})

test_that("deep arithmetic keeps missing-value NOTE places", {
  expr <- paste(rep("x", 50), collapse = " + ")
  prog <- paste0("data a; x = .; y = ", expr, "; run;")
  txt <- as.character(sas_script(sas_translate(prog)))
  r <- sas_run(prog)
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt), env))
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(r, echo = FALSE))
  )
})

test_that("deep arithmetic generation is linear", {
  skip_if_not_perf()
  t50 <- system.time(
    for (i in 1:3) {
      sas_translate(deep_prog(50))
    }
  )[["elapsed"]]
  t200 <- system.time(
    for (i in 1:3) {
      sas_translate(deep_prog(200))
    }
  )[["elapsed"]]
  expect_lt(t200 / max(t50, 0.001), 16)
})

test_that("a long chain uses a few height-sized temporaries", {
  txt <- as.character(sas_script(sas_translate(deep_prog(200))))
  expect_lte(sum(grepl("\\.t[0-9]+ =", txt)), 5L)
})

test_that("nested function calls beyond the parser limit fail loud", {
  expr <- paste0(strrep("abs(", 60), "1", strrep(")", 60))
  expect_error(
    sas_translate(paste0("data a; x = ", expr, "; run;")),
    "deeper than R's parser limit",
    class = "sasonr_unsupported"
  )
})

test_that("a deep prefix-minus chain fails loud in time linear in its depth", {
  skip_if_not_perf()
  neg_prog <- function(d) paste0("data a; x = 1; nn = ", strrep("- ", d), "x; run;")
  run_neg <- function(d) {
    system.time(
      expect_error(
        sas_run(neg_prog(d)),
        "deeper than R's parser limit",
        class = "sasonr_unsupported"
      )
    )[["elapsed"]]
  }
  run_neg(100)
  t500 <- run_neg(500)
  t2000 <- run_neg(2000)
  expect_lt(t2000 / max(t500, 0.001), 8)
})
