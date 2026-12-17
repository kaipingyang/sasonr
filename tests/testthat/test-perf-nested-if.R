# Nested IF-THEN DO blocks and ELSE IF chains as flat calls: one
# sas_if_else() per nesting or chain (not one call per level), the same rows
# as the nested forms, standalone scripts R can parse at any depth, and
# (performance tier, SASONR_PERF_TESTS=true) linear time.

nif_prog <- function(n, body = "y = 1;") {
  paste(
    c(
      "data b;",
      "  set a;",
      sprintf("  if x > %d then do;", seq_len(n) - 1L),
      paste0("  ", body),
      rep("  end;", n),
      "run;"
    ),
    collapse = "\n"
  )
}

nif_chain <- function(n) {
  paste(
    c(
      "data b;",
      "  set a;",
      sprintf(
        "  %sif x > %d then do; y = %d; z = y * 2; end;",
        c("", rep("else ", n - 1L)),
        3L * rev(seq_len(n)),
        seq_len(n)
      ),
      "  else do; y = 0; z = 0; end;",
      "run;"
    ),
    collapse = "\n"
  )
}

nif_script <- function(code, work) {
  format(sas_script(sas_translate(code, work = work), log = "none"))
}

nif_standalone <- function(txt, work) {
  env <- list2env(work)
  for (e in parse(text = txt, keep.source = FALSE)) {
    eval(e, env)
  }
  sas_work(env$s)
}

test_that("nested guards are one flat AND-THEN chain; two levels keep their form", {
  e3 <- quote(sas_if_else(
    sas_if_else(sas_true(a) ~ sas_true(b), .else = FALSE) ~ sas_true(c),
    .else = FALSE
  ))
  expect_identical(
    ds_form_flat_and_then(e3),
    quote(sas_if_else(!sas_true(a) ~ FALSE, !sas_true(b) ~ FALSE, .else = sas_true(c)))
  )
  e2 <- quote(sas_if_else(sas_true(a) ~ sas_true(b), .else = FALSE))
  expect_identical(ds_form_flat_and_then(e2), e2)
  # a condition that is not a truth value is negated through sas_true()
  e4 <- quote(sas_if_else(sas_if_else(x ~ sas_true(b), .else = FALSE) ~ y, .else = FALSE))
  expect_identical(
    ds_form_flat_and_then(e4),
    quote(sas_if_else(!sas_true(x) ~ FALSE, !sas_true(b) ~ FALSE, .else = y))
  )
})

test_that("a flat AND-THEN chain takes the rows of the nested calls", {
  df <- tibble::tibble(x = c(5, 1, NA, 3, 7, 0, sas_missing(".A")))
  seen <- new.env()
  seen$n <- integer()
  f <- function(v) {
    seen$n <- c(seen$n, length(v))
    sas_gt(v, 4)
  }
  nested <- dplyr::mutate(
    df,
    y = sas_if_else(
      sas_if_else(sas_true(sas_gt(x, 0)) ~ sas_true(sas_gt(x, 2)), .else = FALSE) ~ f(x),
      .else = FALSE
    )
  )
  n_nested <- seen$n
  seen$n <- integer()
  flat <- dplyr::mutate(
    df,
    y = sas_if_else(
      !sas_true(sas_gt(x, 0)) ~ FALSE,
      !sas_true(sas_gt(x, 2)) ~ FALSE,
      .else = f(x)
    )
  )
  expect_identical(flat$y, nested$y)
  expect_identical(flat$y, c(1, 0, 0, 0, 1, 0, 0))
  # the last condition runs only on the rows where the others hold
  expect_identical(seen$n, n_nested)
  expect_identical(seen$n, 3L)
})

test_that("an .else that is a sas_if_else() call joins the chain", {
  x <- c(5, 1, NA, 3, 7, 0)
  nested <- sas_if_else(
    sas_gt(x, 6) ~ "a",
    .else = sas_if_else(sas_gt(x, 4) ~ "b", .else = sas_if_else(sas_gt(x, 2) ~ "c", .else = "d"))
  )
  expect_identical(nested, c("b", "d", "d", "c", "a", "d"))
  # the values run only on the rows of their branch (no NOTE for 1 / 0)
  seen <- new.env()
  seen$n <- integer()
  f <- function(v) {
    seen$n <- c(seen$n, length(v))
    v
  }
  out <- sas_if_else(sas_gt(x, 4) ~ f(x), .else = sas_if_else(sas_gt(x, 2) ~ f(-x), .else = 0))
  expect_identical(out, c(5, 0, 0, -3, 7, 0))
  expect_identical(seen$n, c(2L, 1L))
  # without a last .else the rows no branch takes are an error
  expect_error(
    sas_if_else(sas_gt(x, 4) ~ 1, .else = sas_if_else(sas_gt(x, 2) ~ 2)),
    class = "sasonr_error"
  )
  # data frame branches keep the nested evaluation
  df <- tibble::tibble(x = x, y = 0)
  out <- dplyr::mutate(
    df,
    sas_if_else(
      sas_gt(x, 4) ~ tibble::tibble(y = 1),
      .else = sas_if_else(sas_gt(x, 2) ~ tibble::tibble(y = 2), .else = tibble::tibble(y = y))
    )
  )
  expect_identical(out$y, c(1, 0, 0, 2, 1, 0))
})

test_that("deep nested IF-THEN DO blocks give a standalone script with the rows of sas_run()", {
  a <- data.frame(id = 1:8, x = c(70, 1, NA, 30, 80, 0, 55, 61))
  code <- nif_prog(60, "y = 1 / (x - 30);")
  r <- sas_run(code, work = list(a = a))
  expect_identical(r$work$b$y, ifelse(!is.na(a$x) & a$x > 59, 1 / (a$x - 30), NA_real_))
  # the value runs only on the rows of the innermost block (no NOTE for x = 30)
  expect_false(any(grepl("Division by zero", r$log)))
  txt <- nif_script(code, list(a = a))
  # the guard chain, the value under it and the innermost IF around the value
  expect_identical(length(grep("sas_if_else(", txt, fixed = TRUE)), 3L)
  expect_identical(nif_standalone(txt, list(a = a))$b, r$work$b)
})

test_that("an ELSE IF chain of DO blocks is one sas_if_else() with data frame branches", {
  a <- data.frame(id = 1:8, x = c(70, 1, NA, 30, 8, 0, 5, 61))
  code <- nif_chain(3)
  r <- sas_run(code, work = list(a = a))
  expect_identical(r$work$b$y, c(1, 0, 0, 1, 2, 0, 3, 1))
  expect_identical(r$work$b$z, 2 * r$work$b$y)
  txt <- nif_script(code, list(a = a))
  expect_identical(length(grep("sas_if_else(", txt, fixed = TRUE)), 1L)
  expect_identical(length(grep("tibble::tibble(", txt, fixed = TRUE)), 4L)
  expect_identical(nif_standalone(txt, list(a = a))$b, r$work$b)
  deep <- nif_chain(80)
  txt <- nif_script(deep, list(a = a))
  expect_identical(nif_standalone(txt, list(a = a))$b, sas_run(deep, work = list(a = a))$work$b)
})

nif_time <- function(f, n) {
  f(max(2L, n %/% 10L))
  min(replicate(2, system.time(f(n))[["elapsed"]]))
}

test_that("nested IF-THEN DO blocks translate, lay out and run in linear time", {
  skip_if_not_perf()
  a <- data.frame(id = 1:20, x = 1)
  tr <- function(n) sas_translate(nif_prog(n), work = list(a = a))
  lay <- function(n) format(sas_script(tr(n)))
  run <- function(n) sas_run(nif_prog(n), work = list(a = a))
  for (f in list(tr, lay, run)) {
    expect_lt(nif_time(f, 800) / max(nif_time(f, 200), 0.02), 6)
  }
})

test_that("ELSE IF chains of DO blocks translate and run in linear time", {
  skip_if_not_perf()
  a <- data.frame(id = 1:20, x = seq(1, 400, length.out = 20))
  tr <- function(n) format(sas_script(sas_translate(nif_chain(n), work = list(a = a))))
  run <- function(n) sas_run(nif_chain(n), work = list(a = a))
  for (f in list(tr, run)) {
    expect_lt(nif_time(f, 400) / max(nif_time(f, 100), 0.02), 6)
  }
})

test_that("a deep .else nesting of sas_if_else() runs in linear time", {
  skip_if_not_perf()
  df <- data.frame(id = seq_len(1e4), x = round(stats::runif(1e4) * 100, 2))
  nest <- function(n) {
    e <- 0
    for (k in seq_len(n)) {
      e <- rlang::expr(sas_if_else(sas_gt(x, !!(k / n * 100)) ~ !!k, .else = !!e))
    }
    dplyr::mutate(df, y = !!e)
  }
  expect_lt(nif_time(nest, 800) / max(nif_time(nest, 200), 0.02), 6)
})
