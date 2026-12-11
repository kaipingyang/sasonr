# PROC RANK: the order ranks, the TIES= rules, the methods (GROUPS=,
# FRACTION, PERCENT, NPLUS1), BY groups, missing values, the variables of
# OUT= and the two R forms.

rk_have <- paste0(
  "data have;\n  input grp $ x y;\n  datalines;\n",
  "a 10 1\na 20 2\na 20 3\na 30 4\nb 5 5\nb 15 6\n;\nrun;\n"
)

rk_run <- function(text, prog = rk_have) {
  s <- sas_session()
  invisible(sas_run(paste0(prog, text), session = s))
  s
}

rk_out <- function(text, prog = rk_have, member = "out") {
  sas_work(rk_run(text, prog))[[member]]
}

# the 17 significant digits of each value (the exact double)
rk_digits <- function(x) sprintf("%.17g", x)

test_that("TIES= MEAN (the default), LOW, HIGH and DENSE", {
  r <- function(opt) {
    rk_out(paste0("proc rank data=have out=out", opt, "; var x; ranks rx; run;"))$rx
  }
  expect_identical(r(""), c(2, 4.5, 4.5, 6, 1, 3))
  expect_identical(r(" ties=mean"), c(2, 4.5, 4.5, 6, 1, 3))
  expect_identical(r(" ties=low"), c(2, 4, 4, 6, 1, 3))
  expect_identical(r(" ties=high"), c(2, 5, 5, 6, 1, 3))
  expect_identical(r(" ties=dense"), c(2, 4, 4, 5, 1, 3))
  expect_identical(r(" ties=condense"), c(2, 4, 4, 5, 1, 3))
  expect_identical(r(" descending"), c(5, 2.5, 2.5, 1, 6, 4))
})

test_that("GROUPS= is floor(rank * k / (n + 1)), from 0", {
  g <- rk_out("proc rank data=have out=out groups=4; var x; ranks gx; run;")$gx
  expect_identical(g, c(1, 2, 2, 3, 0, 1))
  # whole numbers of rank * k / (n + 1): the order of the arithmetic counts
  prog <- "data h; do i = 1 to 97; x = i; output; end; run;\n"
  o <- rk_out(
    "proc rank data=h out=o groups=2; var x; ranks g; run;",
    prog,
    "o"
  )
  expect_identical(o$g[48:50], c(0, 1, 1))
  o <- rk_out("proc rank data=h out=o groups=4; var x; ranks g; run;", prog, "o")
  expect_identical(o$g[c(24, 49, 73, 74)], c(0, 2, 2, 3))
})

test_that("FRACTION, PERCENT and NPLUS1 multiply the rank by 1/n, 100/n and 1/(n+1)", {
  f <- rk_out("proc rank data=have out=out fraction; var x; ranks fx; run;")$fx
  expect_identical(
    rk_digits(f),
    c(
      "0.33333333333333331",
      "0.83333333333333326",
      "0.83333333333333326",
      "1",
      "0.16666666666666666",
      "0.5"
    )
  )
  p <- rk_out("proc rank data=have out=out percent; var x; ranks px; run;")$px
  expect_identical(
    rk_digits(p),
    c(
      "33.333333333333336",
      "83.333333333333343",
      "83.333333333333343",
      "100",
      "16.666666666666668",
      "50"
    )
  )
  prog <- "data h;\n  input x @@;\n  datalines;\n3 7 7 7 1 9 4 4 12 5 8\n;\nrun;\n"
  n1 <- rk_out("proc rank data=h out=o nplus1; var x; ranks n1; run;", prog, "o")$n1
  expect_identical(
    rk_digits(n1[c(1, 2, 10)]),
    c("0.16666666666666666", "0.66666666666666663", "0.41666666666666663")
  )
  p4 <- rk_out("proc rank data=h out=o percent ties=mean; var x; ranks p; run;", prog, "o")$p
  expect_identical(
    rk_digits(p4[c(2, 7, 9)]),
    c("63.63636363636364", "31.81818181818182", "100.00000000000001")
  )
  # TIES=DENSE: n is the number of distinct values
  f5 <- rk_out("proc rank data=h out=o fraction ties=dense; var x; ranks f; run;", prog, "o")$f
  expect_identical(f5, c(0.25, 0.625, 0.625, 0.625, 0.125, 0.875, 0.375, 0.375, 1, 0.5, 0.75))
  g <- rk_out("proc rank data=h out=o groups=5 ties=high; var x; ranks g; run;", prog, "o")$g
  expect_identical(g, c(0, 3, 3, 3, 0, 4, 1, 1, 4, 2, 3))
})

test_that("SAVAGE scores: a running sum from 1/n, then TIES=", {
  sv <- function(opt) {
    rk_out(paste0("proc rank data=have out=out savage", opt, "; var x; ranks sx; run;"))$sx
  }
  expect_identical(
    rk_digits(sv("")),
    c(
      "-0.6333333333333333",
      "0.19999999999999996",
      "0.19999999999999996",
      "1.4500000000000002",
      "-0.83333333333333337",
      "-0.3833333333333333"
    )
  )
  # ten distinct values: the last bits follow the order of the sum
  prog <- "data h; do x = 1 to 10; output; end; run;\n"
  s10 <- rk_out("proc rank data=h out=o savage; var x; ranks s; run;", prog, "o")$s
  expect_identical(
    rk_digits(s10[4:7]),
    c(
      "-0.52103174603174596",
      "-0.35436507936507933",
      "-0.15436507936507926",
      "0.095634920634920739"
    )
  )
  prog <- paste0(
    "data h;\n  input x @@;\n  datalines;\n",
    "4 7 7 7 2 9 9 9 9 1 . 5 5 3 8 6 1 2 3 4 5 6 7 8 9 10\n;\nrun;\n"
  )
  t <- function(opt) {
    rk_out(paste0("proc rank data=h out=o savage", opt, "; var x; ranks s; run;"), prog, "o")$s
  }
  expect_identical(
    rk_digits(t("")[c(2, 6, 11)]),
    c("-0.057959571164241996", "1.0759581777535068", "NA")
  )
  expect_identical(
    rk_digits(t(" ties=low")[c(2, 6)]),
    c("-0.20391916712383795", "0.53262484442017355")
  )
  expect_identical(
    rk_digits(t(" ties=high")[c(2, 6)]),
    c("0.098101034896364014", "1.8159581777535068")
  )
  expect_identical(
    rk_digits(t(" ties=dense")[c(1, 2)]),
    c("-0.52103174603174596", "0.095634920634920739")
  )
})

test_that("missing values stay as they are and do not count", {
  prog <- paste0(
    "data have;\n  input id x;\n  datalines;\n",
    "1 30\n2 .\n3 10\n4 .A\n5 20\n6 ._\n7 10\n8 .Z\n9 40\n;\nrun;\n"
  )
  o <- rk_out("proc rank data=have out=o; var x; ranks r; run;", prog, "o")
  expect_identical(o$r[c(1, 3, 5, 7, 9)], c(4, 1.5, 3, 1.5, 5))
  expect_identical(sasonr:::sas_miss_code(o$r)[c(2, 4, 6, 8)], c(1L, 2L, 0L, 27L))
  g <- rk_out("proc rank data=have out=o groups=3; var x; ranks g; run;", prog, "o")$g
  expect_identical(g[c(1, 3, 5, 7, 9)], c(2, 0, 1, 0, 2))
  d <- rk_out("proc rank data=have out=o descending ties=dense; var x; ranks d; run;", prog, "o")$d
  expect_identical(d[c(1, 3, 5, 7, 9)], c(2, 4, 3, 4, 1))
})

test_that("BY groups are ranked on their own; the read NOTE comes with BY only", {
  withr::local_options(sasonr.step_notes = TRUE)
  s <- rk_run("proc rank data=have out=out; by grp; var x; ranks rx; run;")
  expect_identical(sas_work(s)$out$rx, c(1, 2.5, 2.5, 4, 1, 2))
  l <- as.character(sas_log(s, echo = FALSE))
  expect_identical(sum(grepl("observations read from the data set WORK.HAVE", l)), 1L)
  s <- rk_run("proc rank data=have out=out; var x; ranks rx; run;")
  l <- as.character(sas_log(s, echo = FALSE))
  expect_false(any(grepl("observations read", l)))
  expect_true(any(grepl(
    "The data set WORK.OUT has 6 observations and 4 variables.",
    l,
    fixed = TRUE
  )))
  prog <- paste0(
    "data have;\n  input trt $ subj x;\n  datalines;\n",
    "A 1 5.5\nA 2 3.25\nA 3 3.25\nA 4 .\nA 5 9\nA 6 1\nB 7 2\nB 8 2\nB 9 2\nC 10 .\n;\nrun;\n"
  )
  g <- rk_out(
    "proc rank data=have out=o groups=3 descending; by trt; var x; ranks g; run;",
    prog,
    "o"
  )$g
  expect_identical(g, c(1, 1, 1, NA, 0, 2, 1, 1, 1, NA))
  g <- rk_out(
    "proc rank data=have out=o groups=2 ties=dense; by trt; var x; ranks g; run;",
    prog,
    "o"
  )$g
  expect_identical(g, c(1, 0, 0, NA, 1, 0, 1, 1, 1, NA))
})

test_that("RANKS variables are new, labelled; without RANKS the VAR variables are replaced", {
  prog <- paste0(
    "data have;\n  input grp $ x y z;\n  label x = 'Weight in kg';\n  format x 6.1 y 4.;\n",
    "  datalines;\na 10 3 1\na 20 2 2\nb 20 1 2\nb 5 . 9\n;\nrun;\n"
  )
  s <- rk_run("proc rank data=have out=o1; var x y; run;", prog)
  o <- sas_work(s)$o1
  m <- sas_meta(s)$o1
  expect_named(o, c("grp", "x", "y", "z"))
  expect_identical(o$x, c(2, 3.5, 3.5, 1))
  expect_identical(m$labels$x, "Values of x Were Replaced by Ranks")
  expect_null(m$formats$x)
  expect_null(m$formats$y)
  # without VAR: every numeric variable
  o <- rk_out("proc rank data=have out=o2 ties=low; run;", prog, "o2")
  expect_identical(o$z, c(1, 2, 2, 4))
  s <- rk_run("proc rank data=have out=o3; var z; ranks rz; label rz = 'My rank'; run;", prog)
  m <- sas_meta(s)$o3
  expect_identical(sas_work(s)$o3$rz, c(1, 2.5, 2.5, 4))
  expect_identical(m$labels$rz, "My rank")
  expect_identical(m$labels$x, "Weight in kg")
  s <- rk_run("proc rank data=have out=o4; var x; ranks rx; run;", prog)
  expect_identical(sas_meta(s)$o4$labels$rx, "Rank for Variable x")
  o <- rk_out("proc rank data=have out=out ties=mean; var x y; ranks rx ry; run;")
  expect_identical(o$ry, c(1, 2, 3, 4, 5, 6))
})

test_that("what is not implemented fails loud", {
  bad <- c(
    "proc rank data=have out=out normal=blom; var x; ranks r; run;",
    "proc rank data=have out=out savage groups=2; var x; ranks r; run;",
    "proc rank data=have out=out fraction percent; var x; ranks r; run;",
    "proc rank data=have; var x; ranks r; run;",
    "proc rank data=have out=out; var grp; ranks r; run;",
    "proc rank data=have out=out; var x y; ranks r; run;",
    "proc rank data=have out=out; var x; ranks y; run;",
    "proc rank data=have out=out; var x; ranks r; format r 5.1; run;",
    "proc rank data=have out=out; var x; ranks r; label x = 'X'; run;"
  )
  for (b in bad) {
    expect_error(
      sas_run(paste0(rk_have, b), on_error = "abort"),
      class = "sasonr_unsupported",
      label = b
    )
  }
})

test_that("the procedure form on a data frame and the step form", {
  scores <- data.frame(trt = c("A", "A", "A", "B", "B"), aval = c(12, 7, 12, 3, 9))
  res <- scores |>
    sas_proc_rank(
      out = "ranked",
      options = sas_rank_options(ties = "low"),
      var = aval,
      ranks = raval
    )
  o <- sas_out(res)
  expect_identical(as.numeric(o$raval), c(4, 2, 4, 1, 3))
  expect_identical(attr(o$raval, "label"), "Rank for Variable aval")
  res <- scores |>
    sas_proc_rank(
      out = "ranked",
      options = sas_rank_options(groups = 2),
      by = trt,
      var = aval,
      ranks = grp
    )
  expect_identical(as.numeric(sas_out(res)$grp), c(1, 0, 1, 0, 1))
  expect_error(sas_rank_options(groups = "4"), class = "sasonr_error")
  expect_error(sas_proc_rank(scores, out = "r", vars = aval), class = "sasonr_error")
  # the step in a session equals the step of a program
  text <- "proc rank data=have out=out groups=4 ties=dense;\n  var x;\n  ranks gx;\nrun;"
  s1 <- rk_run("")
  sas_proc_step(
    s1,
    sas_proc_rank(
      data = "have",
      out = "out",
      options = sas_rank_options(groups = 4, ties = "dense"),
      var = x,
      ranks = gx
    ),
    .sas_src = sas_src(10:13, text)
  )
  s2 <- rk_run(text)
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  l1 <- as.character(sas_log(s1, echo = FALSE))
  expect_identical(l1, tail(as.character(sas_log(s2, echo = FALSE)), length(l1)))
})

test_that("the ranks of many groups take one pass (no loop over groups)", {
  n <- 20000L
  x <- as.numeric(rep(c(3, 1, 2, 2), n / 4L))
  gid <- rep(seq_len(n / 4L), each = 4L)
  r <- sasonr:::rank_values(x, gid, "mean", FALSE, "rank", NULL)
  expect_identical(r[1:8], c(4, 1, 2.5, 2.5, 4, 1, 2.5, 2.5))
})
