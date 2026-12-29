# User formats write each distinct value once and spread the texts back to
# all values (formats.R apply_user_fmt()); the texts are those of the program
# with ranges, LOW / HIGH, exclusive bounds, missing and OTHER below.

ufd_prog <- function(rep_n) {
  rows <- c("17.999 M", "18 F", "64.5 X", "65 M", ". F", "-3 M")
  paste0(
    "proc format;\n",
    "  value agegrp low-<18 = 'child' 18-<65 = 'adult' 65-high = 'senior' . = 'unknown' other = 'odd';\n",
    "  value $sexf 'M' = 'Male' 'F' = 'Female' other = 'Other';\n",
    "run;\n",
    "data work.f;\n  input age sex $;\n  ag = put(age, agegrp.);\n  sx = put(sex, $sexf.);\n",
    "datalines;\n",
    paste(rep(rows, rep_n), collapse = "\n"),
    "\n;\nrun;\n"
  )
}

ufd_ag <- c("child", "adult", "adult", "senior", "unknown", "child")
ufd_sx <- c("Male", "Female", "Other", "Male", "Female", "Male")

test_that("ranges, LOW, HIGH, missing and OTHER give the same texts for repeated values", {
  res <- sas_run(ufd_prog(1L))
  expect_identical(chr_rtrim(res$work$f$ag), ufd_ag)
  expect_identical(chr_rtrim(res$work$f$sx), ufd_sx)
  res <- sas_run(ufd_prog(40L))
  expect_identical(chr_rtrim(res$work$f$ag), rep(ufd_ag, 40L))
  expect_identical(chr_rtrim(res$work$f$sx), rep(ufd_sx, 40L))
})

test_that("special missing values and negative zero are distinct values", {
  x <- c(NA, sas_missing(".A"), sas_missing("._"), -0, 0, NA, sas_missing(".A"))
  expect_identical(value_group_id(x), c(1L, 2L, 3L, 4L, 5L, 1L, 2L))
  expect_identical(value_group_id(c("a", "a ", "a", NA, NA)), c(1L, 2L, 1L, 3L, 3L))
})

test_that("the distinct values are matched against the entries in one call", {
  s <- sas_session()
  on.exit(sas_session_close(s))
  invisible(sas_run(ufd_prog(1L), session = s))
  n <- integer()
  orig <- user_fmt_match
  local_mocked_bindings(
    user_fmt_match = function(x, ...) {
      n[length(n) + 1L] <<- length(x)
      orig(x, ...)
    },
    .package = "sasonr.functions"
  )
  with_fmt_catalog(sas_settings(s)$formats, {
    invisible(sas_format(rep(c(1, 20, 70, NA), 5000L), list(name = "agegrp", char = FALSE)))
    expect_identical(n, 4L)
    n <- integer()
    invisible(sas_format(rep(c("M", "F", "Q"), 5000L), list(name = "sexf", char = TRUE)))
    expect_identical(n, 3L)
  })
})

test_that("latin1 and UTF-8 values are grouped apart; values marked bytes are not grouped", {
  l1 <- "\xe9"
  Encoding(l1) <- "latin1"
  u1 <- enc2utf8(l1)
  b1 <- "\xe9"
  Encoding(b1) <- "bytes"
  expect_identical(value_group_id(c(u1, l1, u1, "a", l1)), c(1L, 2L, 1L, 3L, 2L))
  expect_null(value_group_id(c(b1, "a", b1)))
  old <- options(sasonr.strict = FALSE)
  on.exit(options(old))
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  invisible(sas_run("proc format; value $tf 'M' = 'Male'; run;", session = s))
  with_fmt_catalog(sas_settings(s)$formats, {
    # (text outside ASCII is outside the exact domain of PUT: a warning)
    out <- suppressWarnings(sas_format(c(u1, l1, u1, l1, "M"), list(name = "tf", char = TRUE)))
    e_txt <- as.raw(c(0xc3, 0xa9, 0x20, 0x20, 0x20))
    expect_identical(lapply(out, charToRaw), list(e_txt, e_txt, e_txt, e_txt, charToRaw("Male")))
  })
})
