# Wrappers dropped from translated code only where they are no-ops of the
# helpers they wrap (spec 20 Phase 2): each checked on random and edge inputs
# against the helper form.

rc_edge_num <- function() {
  tiny <- 2.2250738585072014e-308 / 4
  c(
    NA,
    sas_missing(".A"),
    sas_missing(".Z"),
    sas_missing("._"),
    NaN,
    0,
    -0,
    Inf,
    -Inf,
    2.2250738585072014e-308,
    -2.2250738585072014e-308,
    tiny,
    -tiny,
    1,
    -1,
    65,
    1e300,
    -1e300
  )
}

rc_rand_num <- function(n) {
  set.seed(20261216)
  x <- c(rc_edge_num(), stats::rnorm(n), round(stats::runif(n, -100, 100)))
  sample(x)
}

test_that("WHERE takes the SAS truth of its condition (sas_true() dropped)", {
  x <- rc_rand_num(200)
  y <- sample(x)
  ok <- !is.na(x) &
    !is.na(y) &
    !(abs(x) < 2.2250738585072014e-308 & x != 0 & abs(y) < 2.2250738585072014e-308 & y != 0)
  for (cmp in list(sas_eq, sas_ne, sas_lt, sas_le, sas_gt, sas_ge)) {
    v <- cmp(x[ok], y[ok])
    expect_identical(sas_rt_where_cond(v), sas_rt_where_cond(sas_true(v)))
    expect_identical(sas_rt_where_cond(v), sas_true(v))
  }
  # raw values: missing values and 0 are false; a number below the smallest
  # normal number fails loud in both forms
  raw <- x[!(abs(x) < 2.2250738585072014e-308 & x != 0) | is.na(x)]
  expect_identical(sas_rt_where_cond(raw), sas_true(raw))
  expect_error(sas_rt_where_cond(c(1, 2.2250738585072014e-308 / 4)), class = "sasonr_unsupported")
  expect_error(sas_true(c(1, 2.2250738585072014e-308 / 4)), class = "sasonr_unsupported")
  expect_identical(sas_rt_where_cond(c(TRUE, NA, FALSE)), c(TRUE, FALSE, FALSE))
  expect_error(sas_rt_where_cond("a"), class = "sasonr_unsupported")
})

test_that("the WHERE code has no sas_true() and keeps the SAS rows", {
  d <- tibble::tibble(x = rc_edge_num(), s = c(rep(c("a", "b "), 9)))
  code <- "data w; set a; where x > -1 and s ne 'a' or x = .; run;"
  r <- sas_run(code, work = list(a = d))
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_match(txt, "sas_rt_where_cond\\(\\s*x > -1 &", perl = TRUE)
  keep <- sas_true(sas_or(sas_and(sas_gt(d$x, -1), sas_ne(d$s, "a")), sas_eq(d$x, NA)))
  expect_identical(nrow(r$work$w), sum(keep))
})

test_that("the minus of a number constant is written as the negative number", {
  set.seed(20261216)
  cs <- c(
    1,
    65,
    2.2250738585072014e-308,
    1e300,
    .Machine$double.xmax,
    stats::runif(50, 1e-300, 1e10)
  )
  for (v in cs) {
    expect_true(neg_const_ok(v))
    expect_identical(-v, sas_rt_neg(v, .at = c(1L, 1L)))
    # the call -(v) of the generated code, as it prints and parses back
    expect_identical(eval(cg_num(-v)), sas_rt_neg(v, .at = c(1L, 1L)))
  }
  # declined: 0 (the sign of -0 is lost in printed code), missing values,
  # numbers below the smallest normal number, vectors
  for (v in list(0, NA_real_, sas_missing(".A"), 2.2250738585072014e-308 / 4, Inf, c(1, 2), 1L)) {
    expect_false(neg_const_ok(v))
  }
  r <- sas_run("data a; x = -5; y = -0; z = -.; w = -1234567.891; run;")
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_match(txt, "x <- -5", fixed = TRUE)
  expect_match(txt, "w <- -1234567.891\n", fixed = TRUE)
  expect_match(txt, "sas_rt_neg(0", fixed = TRUE)
  expect_identical(r$work$a$x, -5)
})

# One row at a time, as the DATA step: the value of the first arm whose
# condition is true; the rows of each evaluation.
rc_rowwise <- function(conds, vals, default) {
  n <- length(conds[[1]])
  out <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    hit <- FALSE
    for (k in seq_along(conds)) {
      if (sas_true(conds[[k]][i])) {
        out[i] <- vals[[k]][i]
        hit <- TRUE
        break
      }
    }
    if (!hit) out[i] <- default[i]
  }
  out
}

test_that("sas_if_else() equals the row-by-row IF / ELSE IF chain on random inputs", {
  set.seed(20261216)
  n <- 300
  x <- rc_rand_num(n)[seq_len(n)]
  x <- x[!(abs(x) < 2.2250738585072014e-308 & x != 0) | is.na(x)]
  n <- length(x)
  y <- sample(c(rc_edge_num()[1:9], stats::rnorm(n)))[seq_len(n)]
  y[abs(y) < 2.2250738585072014e-308 & y != 0] <- 0
  d <- tibble::tibble(x = x, y = y, g = sample(c(1, 2, 3, NA), n, TRUE))
  for (k in 1:20) {
    a <- stats::runif(1, -2, 2)
    b <- stats::runif(1, -2, 2)
    out <- dplyr::mutate(
      d,
      z = sas_if_else(
        sas_gt(x, a) ~ g,
        sas_and(sas_le(y, b), sas_ne(x, 0)) ~ x,
        sas_f_missing(y) ~ -1,
        .else = y
      ),
      w = sas_if_else(sas_lt(x, a) ~ 0, .else = g),
      # without ELSE: the variable itself keeps its value
      g2 = g,
      g2 = sas_if_else(sas_lt(x, a) ~ 0, .else = g2)
    )
    ref <- rc_rowwise(
      list(sas_gt(x, a), sas_and(sas_le(y, b), sas_ne(x, 0)), sas_f_missing(y)),
      list(d$g, d$x, rep(-1, n)),
      d$y
    )
    expect_identical(out$z, ref)
    expect_identical(out$w, rc_rowwise(list(sas_lt(x, a)), list(rep(0, n)), d$g))
    expect_identical(out$g2, out$w)
    # special missing values keep their kind
    expect_identical(sas_miss_code(out$z), sas_miss_code(ref))
  }
})

test_that("sas_if_else() raises a value's NOTEs only on the rows of its branch", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- "data a; input x y @@; datalines;
1 0 2 1 . 3 4 0 6 2
;
data b; set a;
  if y ne 0 then r = x / y; else if x > 3 then r = log(x - 3); else r = .;
  if x > 1 then do; if y > 1 then w = x / y; else w = -1; end;
run;"
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_match(txt, "sas_if_else(", fixed = TRUE)
  expect_false(grepl("function(.i)", txt, fixed = TRUE))
  expect_false(grepl("dplyr::case_when(", txt, fixed = TRUE))
})

rc_cx <- function(types) {
  new_cx("vec", list(info = lapply(types, function(t) list(type = t))))
}

rc_ops <- c("sas_eq", "sas_ne", "sas_lt", "sas_le", "sas_gt", "sas_ge")

test_that("a numeric comparison with a constant has an R form equal to the helper in filter()", {
  x <- rc_rand_num(300)
  cx <- rc_cx(list(x = "num", y = "num"))
  set.seed(1)
  cs <- c(1, -1, 65, -5, 2.2250738585072014e-308, -2.2250738585072014e-308, 1e300, stats::rnorm(20))
  for (op in rc_ops) {
    for (cc in cs) {
      for (rev in c(FALSE, TRUE)) {
        e <- if (rev) rlang::call2(op, cc, quote(x)) else rlang::call2(op, quote(x), cc)
        cond <- rlang::call2("sas_true", e)
        r <- cg_plain_cond(cond, cx)
        expect_false(identical(r, cond), info = deparse(e))
        expect_false(grepl("sas_", paste(deparse(r), collapse = "")), info = deparse(e))
        helper <- eval(cond, list(x = x))
        plain <- eval(r, list(x = x))
        # filter() keeps the rows where the value is TRUE (NA dropped)
        expect_identical(!is.na(plain) & plain, helper, info = deparse(e))
      }
    }
  }
})

test_that("AND / OR of R-form comparisons keep the rows the helpers keep", {
  set.seed(2)
  x <- rc_rand_num(200)
  y <- sample(x)
  cx <- rc_cx(list(x = "num", y = "num"))
  leaf <- function() {
    v <- sample(c("x", "y"), 1)
    k <- sample(1:4, 1)
    if (k == 1) {
      # no R form: kept as the helper under sas_true()
      return(rlang::call2(sample(rc_ops, 1), quote(x), quote(y)))
    }
    rlang::call2(sample(rc_ops, 1), rlang::sym(v), round(stats::rnorm(1) * 2, 1) + 0.05)
  }
  tree <- function(d) {
    if (d == 0 || stats::runif(1) < 0.3) {
      return(leaf())
    }
    rlang::call2(sample(c("sas_and", "sas_or"), 1), tree(d - 1), tree(d - 1))
  }
  for (k in 1:200) {
    cond <- rlang::call2("sas_true", tree(3))
    r <- cg_plain_cond(cond, cx)
    helper <- eval(cond, list(x = x, y = y))
    plain <- eval(r, list(x = x, y = y))
    expect_identical(!is.na(plain) & plain, helper, info = paste(deparse(cond), collapse = ""))
  }
})

test_that("comparisons without a proven R form keep the helper", {
  cx <- rc_cx(list(x = "num", y = "num", s = "char"))
  for (e in list(
    quote(sas_gt(x, 0)),
    quote(sas_eq(x, NA_real_)),
    quote(sas_gt(x, y)),
    quote(sas_eq(s, "a")),
    quote(sas_lt(s, "b")),
    quote(sas_not(sas_gt(x, 1))),
    quote(sas_gt(x, 1e-310)),
    quote(sas_gt(z, 1)),
    quote(sas_gt(x, sas_rt_neg(0, .at = c(1L, 1L))))
  )) {
    cond <- rlang::call2("sas_true", e)
    expect_identical(cg_plain_cond(cond, cx), cond, info = deparse(e))
  }
  # a number below the smallest normal number against 0: the helper takes it
  # as 0, R would not
  tiny <- 2.2250738585072014e-308 / 4
  expect_identical(sas_true(sas_gt(tiny, 0)), FALSE)
  expect_true(tiny > 0)
})

test_that("WHERE and a subsetting IF use the R form; groups keep the SAS rows", {
  d <- tibble::tibble(
    g = rep(c("a", "b"), each = 7),
    x = rc_edge_num()[-c(8:9, 12:13)],
    s = rep(c("F", "M  "), 7)
  )
  code <- "data w; set a; where x < 1 and s = 'F'; run;
data i; set a; if x >= -1 or x = .A; run;
data k; set a; by g; if x ne 65; run;"
  r <- sas_run(code, work = list(a = d))
  rows <- sas_run(code, work = list(a = d), level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_match(
    txt,
    "sas_rt_where_cond((x < 1 | is.na(x)) & sas_true(sas_eq(s, \"F\")))",
    fixed = TRUE
  )
  expect_match(
    txt,
    "dplyr::filter\\(\\s*x >= -1 \\| sas_true\\(sas_eq\\(x, sas_missing\\(\".A\"\\)\\)\\)",
    perl = TRUE
  )
  expect_match(txt, "dplyr::filter(x != 65 | is.na(x))", fixed = TRUE)
  expect_identical(nrow(r$work$w), sum(sas_true(sas_and(sas_lt(d$x, 1), sas_eq(d$s, "F")))))
})
