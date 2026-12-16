# PRXPARSE ids, working lengths (LENGTHM, PUT with a default width), LGAMMA,
# ISO 8601 / ANYDT / B8601DA / TRAILSGN informats, YYMM / MMYY formats in the
# year 10000 and E8601DN of special missing values.

fmt <- function(x, text) sas_format(x, sas_fmt_text(text))
inp <- function(s, informat) {
  a <- sas_run(sprintf("data a; r = input('%s', %s); e = _error_; run;", s, informat))$work$a
  list(r = a$r, e = a$e)
}

test_that("PRXPARSE ids are numbered from 1 in each step", {
  res <- sas_run(
    "data a; id = prxparse('/a/'); run;
     data b; id = prxparse('/a+/i'); run;
     data c; id = prxparse('/a|b/'); run;"
  )
  expect_identical(res$work$a$id, 1)
  expect_identical(res$work$b$id, 1)
  expect_identical(res$work$c$id, 1)
  # a constant pattern is compiled once: the same id on every call
  res <- sas_run(
    "data a; do i = 1 to 3; id = prxparse('/a/'); id2 = prxparse('/b/'); output; end; run;"
  )
  expect_identical(res$work$a$id, c(1, 1, 1))
  expect_identical(res$work$a$id2, c(2, 2, 2))
})

test_that("LENGTHM and PUT keep 32767 bytes for REPEAT, CATS, CATX, TRANWRD and QUOTE", {
  res <- sas_run(
    "data a;
       m1 = lengthm(repeat('ab', 99));
       m2 = lengthm(cats('a'));
       m3 = lengthm(upcase(repeat('ab', 2)));
       m4 = lengthm(repeat('ab', 2) || 'x');
       m5 = lengthm('abc  ');
       m6 = lengthm(123);
       p = put(repeat('x', 199), $upcase.);
       v = vlength(p);
       w = repeat('ab', 99);
       vw = vlength(w);
       x = upcase(repeat('ab', 99));
       vx = vlength(x);
     run;"
  )
  a <- res$work$a
  expect_identical(c(a$m1, a$m2, a$m3, a$m4, a$m5, a$m6), c(32767, 32767, 32767, 32767, 5, 12))
  expect_identical(a$v, 32767)
  expect_identical(a$vw, 200)
  expect_identical(a$vx, 200)
  # WHERE: a variable of length 200 against the 32767 of the expression
  res <- sas_run(
    "data w; w1 = repeat('ab', 99); ref = lengthm(repeat('ab', 99)); run;
     data b; set w; where lengthm(w1) = ref; run;"
  )
  expect_identical(nrow(res$work$b), 0L)
  # the kept length of other function results is not known
  unsup <- function(code) {
    expect_error(sas_run(code, on_error = "abort"), class = "sasonr_unsupported")
  }
  unsup("data a; m = lengthm(left('ab ')); run;")
  unsup("data a; m = lengthm(upcase(cats('a'))); run;")
  unsup("data a; length v $2; v = 'x'; m = lengthm(repeat('ab', 2) || v); run;")
  unsup("data a; p = put(quote('a'), $char.); run;")
})

test_that("LGAMMA fails loud where its last digits are not known", {
  expect_identical(sas_fn_lgamma(c(10, 0.5, 100, 1, 2)), lgamma(c(10, 0.5, 100, 1, 2)))
  expect_error(sas_fn_lgamma(1.5), class = "sasonr_unsupported")
})

test_that("ISO 8601 informats: parts out of range are missing without an error", {
  expect_identical(inp("10:61:00", "e8601tm."), list(r = NA_real_, e = 0))
  expect_identical(inp("10:61:00", "is8601tm."), list(r = NA_real_, e = 0))
  expect_identical(inp("25:00:00", "e8601tm."), list(r = NA_real_, e = 0))
  expect_identical(inp("10:30:60", "is8601tm."), list(r = NA_real_, e = 0))
  expect_identical(inp("10:30", "e8601tm."), list(r = 37800, e = 0))
  expect_identical(inp("1030", "e8601tm."), list(r = NA_real_, e = 1))
  expect_identical(inp("2024-03-15T24:00:00", "is8601dt."), list(r = NA_real_, e = 0))
  expect_identical(inp("2024-03-15T25:00:00", "e8601dt."), list(r = NA_real_, e = 0))
  expect_identical(inp("2024-03-15T10:30:61", "is8601dt."), list(r = NA_real_, e = 0))
  expect_identical(inp("2024-03-15T10:30:15", "is8601dt."), list(r = 2026117815, e = 0))
})

test_that("ANYDTTME and ANYDTDTM add up minutes and seconds out of range", {
  expect_identical(inp("10:61:00", "anydttme."), list(r = 39660, e = 0))
  expect_identical(inp("10:30:61", "anydttme."), list(r = 37861, e = 0))
  expect_identical(inp("99:61:00", "anydttme."), list(r = 360060, e = 0))
  expect_identical(inp("10:61", "anydtdtm."), list(r = 39660, e = 0))
  expect_identical(inp("15MAR2024:24:00:00", "anydtdtm."), list(r = 2026166400, e = 0))
  expect_identical(inp("15MAR2024:10:61:00", "anydtdtm."), list(r = 2026119660, e = 0))
  expect_identical(inp("2024-03-15T24:00:00", "anydtdtm."), list(r = NA_real_, e = 0))
  # the default width 19 cuts the fraction to a period: invalid
  expect_identical(inp("15MAR2024:10:30:15.5", "anydtdtm."), list(r = NA_real_, e = 1))
  expect_identical(inp("10:30.", "anydtdtm."), list(r = NA_real_, e = 1))
  # parts out of range with AM, PM or a sign
  unsup <- function(s, f) {
    expect_error(
      sas_run(sprintf("data a; r = input('%s', %s); run;", s, f), on_error = "abort"),
      class = "sasonr_unsupported"
    )
  }
  unsup("10:61 PM", "anydttme.")
  unsup("12:61 AM", "anydttme.")
  unsup("-10:61", "anydttme.")
  unsup("10:61 PM", "anydtdtm.")
  unsup("15MAR2024:10:61 PM", "anydtdtm20.")
  expect_identical(inp("10:30 PM", "anydttme."), list(r = 81000, e = 0))
  expect_identical(inp("-10:30", "anydttme."), list(r = -37800, e = 0))
})

test_that("B8601DA reads a year and a month; TRAILSGN rejects parentheses", {
  expect_identical(inp("202403", "b8601da."), list(r = 23436, e = 0))
  expect_identical(inp("2024-03", "b8601da."), list(r = 23436, e = 0))
  expect_identical(inp("158210", "b8601da."), list(r = -137788, e = 0))
  expect_identical(inp("202413", "b8601da."), list(r = NA_real_, e = 1))
  expect_identical(inp("158101", "b8601da."), list(r = NA_real_, e = 1))
  expect_identical(inp("(12)", "trailsgn6."), list(r = NA_real_, e = 1))
  expect_identical(inp("12-", "trailsgn6."), list(r = -12, e = 0))
})

test_that("YYMM and MMYY formats write a year after 9999 as asterisks", {
  expect_identical(fmt(2936548, "yymmd."), "****-01")
  expect_identical(fmt(2936548, "mmyys."), "01/****")
  expect_identical(fmt(3e6, "yymmd."), "****-09")
  expect_identical(fmt(2936548, "yymmd5."), "00-01")
  expect_identical(fmt(2936548, "mmyys5."), "01/00")
  expect_identical(fmt(2936548, "yymm7."), "****M01")
  expect_identical(fmt(2936548, "mmyy7."), "01M****")
  expect_identical(fmt(2936548, "yymmn6."), "****01")
  expect_identical(fmt(2936549, "yymmn8."), " 1000001")
  expect_identical(fmt(3e6, "yymmn8."), " 1017309")
  expect_identical(fmt(6999998, "yymmd7."), "*******")
  expect_identical(fmt(2936547, "yymmd."), "9999-12")
  for (f in c("yymmd10.", "mmyys8.", "mmyys9.", "yymmn9.", "yymmn10.", "yymmn7.")) {
    expect_error(fmt(2936548, f), class = "sasonr_unsupported")
  }
  expect_identical(fmt(2936548, "mmyys10."), "   01/****")
  expect_error(fmt(2936549, "yymmd5."), class = "sasonr_unsupported")
})

test_that("E8601DN writes a special missing value as an ordinary one", {
  expect_identical(fmt(sas_missing("A"), "e8601dn."), "         .")
  expect_identical(fmt(sas_missing("_"), "e8601dn."), "         .")
  expect_identical(fmt(sas_missing("A"), "e8601da."), "         A")
})
