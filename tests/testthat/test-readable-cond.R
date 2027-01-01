# Wrappers dropped from translated code only where they are no-ops of the
# helpers they wrap (spec 20 Phase 2): each checked on random and edge inputs
# against the helper form.

rc_edge_num <- function() {
  tiny <- 2.2250738585072014e-308 / 4
  c(
    NA,
    sas_na(".A"),
    sas_na(".Z"),
    sas_na("._"),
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
  v <- lapply(list(sas_eq, sas_ne, sas_lt, sas_le, sas_gt, sas_ge), function(cmp) {
    cmp(x[ok], y[ok])
  })
  expect_identical(
    lapply(v, sas_rt_where_cond),
    lapply(v, function(z) sas_rt_where_cond(sas_true(z)))
  )
  expect_identical(lapply(v, sas_rt_where_cond), lapply(v, sas_true))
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
  expect_match(txt, "sas_rt_where_cond(sas_expr(\"x > -1 and s ne 'a' or x = .\"))", fixed = TRUE)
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
  expect_equal(which(!(vapply(cs, neg_const_ok, NA))), integer(), ignore_attr = TRUE)
  negs <- vapply(cs, sas_neg, 0, .at = c(1L, 1L))
  expect_identical(-cs, negs)
  # the call -(v) of the generated code, as it prints and parses back
  expect_identical(vapply(cs, function(v) eval(cg_num(-v)), 0), negs)
  # declined: 0 (the sign of -0 is lost in printed code), missing values,
  # numbers below the smallest normal number, vectors
  declined <- list(0, NA_real_, sas_na(".A"), 2.2250738585072014e-308 / 4, Inf, c(1, 2), 1L)
  expect_identical(vapply(declined, neg_const_ok, NA), rep(FALSE, length(declined)))
  r <- sas_run("data a; x = -5; y = -0; z = -.; w = -1234567.891; run;")
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_match(txt, "x <- -5", fixed = TRUE)
  expect_match(txt, "w <- -1234567.891\n", fixed = TRUE)
  expect_match(txt, "sas_neg(0", fixed = TRUE)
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
        sas_fn_missing(y) ~ -1,
        .else = y
      ),
      w = sas_if_else(sas_lt(x, a) ~ 0, .else = g),
      # without ELSE: the variable itself keeps its value
      g2 = g,
      g2 = sas_if_else(sas_lt(x, a) ~ 0, .else = g2)
    )
    ref <- rc_rowwise(
      list(sas_gt(x, a), sas_and(sas_le(y, b), sas_ne(x, 0)), sas_fn_missing(y)),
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
  grid <- expand.grid(op = rc_ops, cc = cs, rev = c(FALSE, TRUE), stringsAsFactors = FALSE)
  one <- function(i) {
    op <- grid$op[i]
    cc <- grid$cc[i]
    e <- if (grid$rev[i]) rlang::call2(op, cc, quote(x)) else rlang::call2(op, quote(x), cc)
    cond <- rlang::call2("sas_true", e)
    r <- cg_plain_cond(cond, cx)
    plain <- eval(r, list(x = x))
    c(
      rewritten = !identical(r, cond),
      no_helper = !grepl("sas_", paste(deparse(r), collapse = "")),
      # filter() keeps the rows where the value is TRUE (NA dropped)
      same_rows = identical(!is.na(plain) & plain, eval(cond, list(x = x)))
    )
  }
  res <- vapply(seq_len(nrow(grid)), one, logical(3))
  expect_equal(which(!(res)), integer(), ignore_attr = TRUE)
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
  same <- vapply(
    1:200,
    function(k) {
      cond <- rlang::call2("sas_true", tree(3))
      r <- cg_plain_cond(cond, cx)
      helper <- eval(cond, list(x = x, y = y))
      plain <- eval(r, list(x = x, y = y))
      identical(!is.na(plain) & plain, helper)
    },
    NA
  )
  expect_identical(which(!same), integer())
})

test_that("comparisons without a proven R form keep the helper", {
  cx <- rc_cx(list(x = "num", y = "num", s = "char"))
  es <- list(
    quote(sas_gt(x, 0)),
    quote(sas_eq(x, NA_real_)),
    quote(sas_gt(x, y)),
    quote(sas_eq(s, "a")),
    quote(sas_lt(s, "b")),
    quote(sas_not(sas_gt(x, 1))),
    quote(sas_gt(x, 1e-310)),
    quote(sas_gt(z, 1)),
    quote(sas_gt(x, sas_neg(0, .at = c(1L, 1L))))
  )
  conds <- lapply(es, function(e) rlang::call2("sas_true", e))
  expect_identical(lapply(conds, cg_plain_cond, cx), conds)
  # a number below the smallest normal number against 0: the helper takes it
  # as 0, R would not
  tiny <- 2.2250738585072014e-308 / 4
  expect_identical(sas_true(sas_gt(tiny, 0)), FALSE)
  expect_true(tiny > 0)
})

test_that("WHERE uses the declared form; a subsetting IF uses the R form; groups keep the SAS rows", {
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
  expect_match(txt, "where = sas_expr(\"x < 1 and s = 'F'\")", fixed = TRUE)
  expect_match(txt, "dplyr::filter(sas_expr(\"x >= -1 or x = .A\"))", fixed = TRUE)
  expect_match(txt, "dplyr::filter(x != 65 | is.na(x))", fixed = TRUE)
  expect_identical(nrow(r$work$w), sum(sas_true(sas_and(sas_lt(d$x, 1), sas_eq(d$s, "F")))))
})

test_that("a guard comparison in R form is the helper's truth on every value", {
  x <- rc_rand_num(200)
  cs <- c(1, -1, 65, -0.5, 2.2250738585072014e-308, -2.2250738585072014e-308, 1e300, -1e300)
  cx <- list(mode = "vec", an = list(info = list(x = list(type = "num"))))
  grid <- expand.grid(h = names(plain_ops), k = cs, stringsAsFactors = FALSE)
  one <- function(i) {
    h <- grid$h[i]
    k <- grid$k[i]
    cond <- rlang::call2("sas_true", rlang::call2(h, quote(x), k))
    r <- cg_guard_cond(cond, cx)
    got <- eval(r, list(x = x))
    c(
      rewritten = !identical(r, cond),
      is_guard = is_guard_compare(r),
      no_na = !anyNA(got),
      same = identical(got, sas_true(get(h)(x, k)))
    )
  }
  expect_equal(
    which(!(vapply(seq_len(nrow(grid)), one, logical(4)))),
    integer(),
    ignore_attr = TRUE
  )
  # the constant 0 keeps the helper (a number below the smallest normal
  # number compares as 0 there)
  conds0 <- lapply(names(plain_ops), function(h) {
    rlang::call2("sas_true", rlang::call2(h, quote(x), 0))
  })
  expect_identical(lapply(conds0, cg_guard_cond, cx), conds0)
  # AND / OR of comparisons, a guard of an enclosing block, a negation
  e <- quote(.g1 & sas_true(sas_or(sas_gt(x, 1), sas_and(sas_le(x, -1), sas_ne(x, 65)))))
  r <- cg_guard_cond(e, cx)
  expect_identical(
    r,
    quote(.g1 & ((!is.na(x) & x > 1) | ((x <= -1 | is.na(x)) & (x != 65 | is.na(x)))))
  )
  g1 <- sample(c(TRUE, FALSE), length(x), replace = TRUE)
  want <- g1 & sas_true(sas_or(sas_gt(x, 1), sas_and(sas_le(x, -1), sas_ne(x, 65))))
  expect_identical(eval(r, list(x = x, .g1 = g1)), want)
  expect_true(ds_form_is_truth(r[[3]]))
})

test_that("guard columns are written in R form; values and log unchanged", {
  d <- tibble::tibble(
    x = c(NA, sas_na(".A"), 0, -0, -1, 1, 2, 65, -5, Inf, -Inf, 0.5),
    s = rep(c("a", "b"), 6)
  )
  code <- "data b; set a;
  if x > 1 then do; z = 1; if s = 'a' then w = 2; end;
  select;
    when (x <= -1) z = 2;
    when (x = 0) w = 3;
    otherwise z = 4;
  end;
run;"
  r <- sas_run(code, work = list(a = d))
  rows <- sas_run(code, work = list(a = d), level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  tr <- sas_translate(code, work = list(a = d))
  txt <- paste(tr$steps[[length(tr$steps)]]$code, collapse = "\n")
  expect_match(txt, ".g1 = !is.na(x) & x > 1", fixed = TRUE)
  expect_match(txt, "x <= -1 | is.na(x)", fixed = TRUE)
  # the constant 0 keeps the helper
  expect_match(txt, "sas_true(sas_eq(x, 0))", fixed = TRUE)
  expect_false(grepl("sas_true(sas_gt(x, 1))", txt, fixed = TRUE))
})
