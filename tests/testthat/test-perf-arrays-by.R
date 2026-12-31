# Code paths that grew faster than the program at the 0.1.2 complexity audit:
# many BY variables (FIRST./LAST. columns of every prefix of the keys) and many
# small DO loops over arrays (a fixed limit on the unrolled statements turned
# the step row-wise at a size).  The same results as the forms they replaced,
# and (performance tier, SASONR_PERF_TESTS=true) linear time.

test_that("the chained FIRST./LAST. columns equal those of every key prefix", {
  set.seed(3)
  n <- 60
  nb <- 14L
  by <- paste0("b", seq_len(nb))
  df <- as.data.frame(stats::setNames(
    lapply(seq_len(nb), function(k) {
      if (k %% 3 == 0) {
        sort(sample(c("a", "b ", "b"), n, TRUE))
      } else {
        sample(c(1, 2, NA, -0, 0), n, TRUE)
      }
    }),
    by
  ))
  calls <- by_flag_calls(by)
  expect_identical(names(calls), paste0(c("first.", "last."), rep(by, each = 2L)))
  env <- list2env(as.list(df), parent = asNamespace("sasonr"))
  for (k in seq_len(nb)) {
    for (side in c("first.", "last.")) {
      nm <- paste0(side, by[k])
      got <- eval(calls[[nm]], env)
      assign(nm, got, envir = env)
      f <- if (side == "first.") sas_first else sas_last
      want <- do.call(f, unname(as.list(df[by[seq_len(k)]])))
      expect_identical(got, want, label = nm)
    }
  }
  # the first ones keep the call of the key prefix (the translations of
  # steps with few BY variables do not change)
  expect_identical(calls[["first.b3"]], quote(sas_first(b1, b2, b3)))
  expect_true(is_by_flag_call(calls[["last.b12"]]))
  expect_false(is_by_flag_call(quote(pmax(a, b))))
})

test_that("a step with many BY variables gives the FIRST./LAST. of each", {
  nb <- 12L
  by <- paste0("b", seq_len(nb))
  a <- data.frame(id = 1:8)
  for (v in by) {
    a[[v]] <- 1
  }
  a$b10 <- c(1, 1, 1, 2, 2, 2, 3, 3)
  a$b12 <- c(1, 2, 2, 1, 1, 2, 1, 1)
  code <- paste(
    "data b; set a;",
    paste0("by ", paste(by, collapse = " "), ";"),
    "f9 = first.b9; f10 = first.b10; l11 = last.b11; f12 = first.b12; l12 = last.b12;",
    "run;",
    "data m; merge a(in = x) a; ",
    paste0("by ", paste(by, collapse = " "), ";"),
    "f12 = first.b12; l10 = last.b10;",
    "run;"
  )
  r <- sas_run(code, work = list(a = a))
  b <- r$work$b
  expect_identical(b$f9, c(1, rep(0, 7)))
  expect_identical(b$f10, c(1, 0, 0, 1, 0, 0, 1, 0))
  expect_identical(b$l11, c(0, 0, 1, 0, 0, 1, 0, 1))
  expect_identical(b$f12, c(1, 1, 0, 1, 0, 1, 1, 0))
  expect_identical(b$l12, c(1, 0, 1, 0, 1, 1, 0, 1))
  m <- r$work$m
  expect_identical(m$f12, c(1, 1, 0, 1, 0, 1, 1, 0))
  expect_identical(m$l10, c(0, 0, 1, 0, 0, 1, 0, 1))
})

# a step of `n` arrays, each filled by a small DO loop
many_array_loops <- function(n) {
  paste(
    c(
      "data b;",
      "  set a;",
      unlist(lapply(seq_len(n), function(k) {
        c(
          sprintf("  array a%d{3} a%d_1-a%d_3;", k, k, k),
          sprintf("  do i = 1 to 3; a%d{i} = i * x + %d; end;", k, k)
        )
      })),
      "run;"
    ),
    collapse = "\n"
  )
}

test_that("many small DO loops over arrays unroll and give the row-wise values", {
  # 40 loops: the same unrolling and lowering; the performance tier keeps the
  # 450 loops that passed the former fixed limit on the unrolled statements
  a <- data.frame(id = 1:5, x = c(1, 2, NA, 4, 5))
  code <- many_array_loops(40L)
  tr <- sas_translate(code, work = list(a = a))
  expect_false(any(grepl("level L3", format(sas_script(tr)), fixed = TRUE)))
  r1 <- sas_run(code, work = list(a = a))$work$b
  r3 <- sas_run(code, work = list(a = a), level = "L3")$work$b
  expect_identical(r1, r3)
  expect_identical(r1$a40_3, 3 * a$x + 40)
  expect_identical(r1$i, rep(4, 5))
})

test_that("450 small DO loops over arrays (past the former fixed limit) stay vectorised", {
  skip_if_not_perf()
  a <- data.frame(id = 1:5, x = c(1, 2, NA, 4, 5))
  code <- many_array_loops(450L)
  tr <- sas_translate(code, work = list(a = a))
  expect_false(any(grepl("level L3", format(sas_script(tr)), fixed = TRUE)))
  r1 <- sas_run(code, work = list(a = a))$work$b
  r3 <- sas_run(code, work = list(a = a), level = "L3")$work$b
  expect_identical(r1, r3)
  expect_identical(r1$a450_3, 3 * a$x + 450)
  expect_identical(r1$i, rep(4, 5))
})

test_that("stmt_count() counts nested statements", {
  a <- list(stmt = "assign")
  ss <- list(
    list(
      stmt = "if",
      then = list(stmt = "do", kind = "block", body = list(a, a)),
      "else" = a
    ),
    list(stmt = "do", kind = "iter", body = list(a)),
    a
  )
  # IF, its DO block and two assignments, the ELSE assignment, the DO loop
  # and its assignment, the last assignment
  expect_identical(stmt_count(ss), 8L)
  expect_identical(stmt_count(list()), 0L)
})

test_that("many BY variables translate in linear time", {
  skip_if_not_perf()
  prog <- function(n) {
    by <- paste0("b", seq_len(n))
    paste(
      "data b; set a;",
      paste0("by ", paste(by, collapse = " "), ";"),
      sprintf("if first.%s then f = 1; else f = 0;", by[n]),
      "run;"
    )
  }
  work <- function(n) {
    df <- data.frame(id = 1:100)
    for (v in paste0("b", seq_len(n))) {
      df[[v]] <- 1
    }
    list(a = df)
  }
  tm <- function(n) {
    min(replicate(2, system.time(sas_translate(prog(n), work = work(n)))[["elapsed"]]))
  }
  tm(20)
  expect_lt(tm(400) / max(tm(100), 0.02), 6)
})

test_that("many arrays with DO loops run in linear time", {
  skip_if_not_perf()
  a <- data.frame(id = 1:50, x = 1)
  prog <- function(n) {
    paste(
      c(
        "data b; set a;",
        unlist(lapply(seq_len(n), function(k) {
          c(
            sprintf("array a%d{3} a%d_1-a%d_3;", k, k, k),
            sprintf("do i = 1 to 3; a%d{i} = i * x; end;", k)
          )
        })),
        "run;"
      ),
      collapse = "\n"
    )
  }
  tm <- function(n) {
    min(replicate(2, system.time(sas_run(prog(n), work = list(a = a)))[["elapsed"]]))
  }
  tm(20)
  expect_lt(tm(400) / max(tm(100), 0.02), 6)
})
