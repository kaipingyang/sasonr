# Linearity of the layout of translated code (performance tier: run with
# SASONR_PERF_TESTS=true): 4 times the input takes far less than 16 times
# the time.

test_that("laying out 200 statements takes about 4 times 50", {
  skip_if_not_perf()
  prog <- function(n) {
    paste0(
      "data a; x = 1; length c $200;\n",
      paste0(
        "if x > ",
        seq_len(n),
        " then y",
        seq_len(n),
        " = (x - ",
        seq_len(n),
        ") / x;",
        collapse = "\n"
      ),
      "\nrun;"
    )
  }
  t_of <- function(n) {
    code <- prog(n)
    system.time(
      for (i in 1:3) {
        sas_script(sas_translate(code))
      }
    )[["elapsed"]]
  }
  t_of(20)
  expect_lt(t_of(200) / max(t_of(50), 0.01), 8)
})

test_that("a long select list and a long pipeline lay out in linear time", {
  skip_if_not_perf()
  sel <- function(n) {
    paste0(
      "create table b as select ",
      paste0("x", seq_len(n), " as y", seq_len(n), collapse = ", "),
      " from a;"
    )
  }
  t_sql <- function(n) {
    s <- sel(n)
    system.time(
      for (i in 1:3) {
        sql_layout(s)
      }
    )[["elapsed"]]
  }
  t_sql(50)
  expect_lt(t_sql(2000) / max(t_sql(500), 0.01), 8)
  pipe <- function(n) {
    cg_pipe(
      quote(sas_rt_ds(work, "a")),
      lapply(seq_len(n), function(k) rlang::call2(quote(dplyr::mutate), !!paste0("v", k) := k)),
      target = "b"
    )
  }
  t_pipe <- function(n) {
    p <- pipe(n)
    system.time(
      for (i in 1:3) {
        cg_format(p)
      }
    )[["elapsed"]]
  }
  t_pipe(50)
  expect_lt(t_pipe(800) / max(t_pipe(200), 0.01), 8)
})

test_that("translating DATALINES is linear in the data lines", {
  skip_if_not_perf()
  prog <- function(n) {
    paste(
      c(
        "data a;",
        "  input id x c $;",
        "  datalines;",
        sprintf("%d %d A%d", seq_len(n), seq_len(n) %% 97, seq_len(n)),
        ";",
        "run;"
      ),
      collapse = "\n"
    )
  }
  t_of <- function(n) {
    code <- prog(n)
    system.time(sas_script(sas_translate(code)))[["elapsed"]]
  }
  t_of(500L)
  t1 <- t_of(5000L)
  t2 <- t_of(20000L)
  expect_lt(t2 / max(t1, 0.05), 6)
})
