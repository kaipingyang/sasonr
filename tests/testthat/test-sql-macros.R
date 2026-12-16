# Unit tests for DuckDB SAS scalar macros (inst/duckdb/sas_macros.sql and R/sql_macros.R).

local_duck_macros <- function(env = parent.frame()) {
  drv <- suppressMessages(duckdb::duckdb(dbdir = ":memory:"))
  con <- DBI::dbConnect(drv)
  withr::defer(
    {
      try(DBI::dbDisconnect(con), silent = TRUE)
      try(duckdb::duckdb_shutdown(drv), silent = TRUE)
    },
    envir = env
  )
  DBI::dbExecute(con, "SET threads = 1")
  sql_macros_install(con)
  con
}

dbl_hex16 <- function(x) {
  vapply(
    as.double(x),
    function(v) {
      if (is.na(v) && !is.nan(v)) {
        return(".")
      }
      b <- writeBin(v, raw())
      if (.Platform$endian == "little") {
        b <- rev(b)
      }
      toupper(paste(as.character(b), collapse = ""))
    },
    ""
  )
}

test_that("sql_macro_registry() has expected columns and statuses", {
  reg <- sql_macro_registry()
  expect_s3_class(reg, "data.frame")
  expect_identical(names(reg), c("fn", "macro", "arg_types", "status"))
  expect_true(all(reg$status %in% c("exact", "pending")))
  expect_identical(nrow(reg), 134L)
  expect_true(all(startsWith(reg$macro, "sas_fn_")))
  expect_true(all(nzchar(reg$fn)))
  expect_true(all(nzchar(reg$arg_types)))
})

test_that("sql_macros_install() installs macros idempotently on a connection", {
  con <- local_duck_macros()
  expect_identical(sql_macros_install(con), con)
  res <- DBI::dbGetQuery(con, "SELECT sas_fn_abs(-3.5) AS a, sas_fn_length('abc  ') AS l")
  expect_identical(res$a$value, 3.5)
  expect_false(res$a$invalid)
  expect_identical(res$l, 3)
})

test_that("sql_macros_install() defines every macro in one submission", {
  drv <- suppressMessages(duckdb::duckdb(dbdir = ":memory:"))
  con <- DBI::dbConnect(drv)
  withr::defer({
    try(DBI::dbDisconnect(con), silent = TRUE)
    try(duckdb::duckdb_shutdown(drv), silent = TRUE)
  })
  n_exec <- 0L
  exec <- DBI::dbExecute
  local_mocked_bindings(
    dbExecute = function(conn, statement, ...) {
      n_exec <<- n_exec + 1L
      exec(conn, statement, ...)
    },
    .package = "DBI"
  )
  sql_macros_install(con)
  expect_identical(n_exec, 1L)
  defined <- DBI::dbGetQuery(
    con,
    "SELECT DISTINCT function_name FROM duckdb_functions() WHERE function_type = 'macro'"
  )$function_name
  sql <- readLines(sql_macros_path(), warn = FALSE, encoding = "UTF-8")
  made <- unique(tolower(sub(
    "^.*?MACRO\\s+([A-Za-z0-9_]+).*$",
    "\\1",
    grep("CREATE OR REPLACE", sql, value = TRUE),
    perl = TRUE
  )))
  expect_length(made, 123L)
  expect_setequal(intersect(made, defined), made)
})

test_that("MISSING, N, NMISS, COALESCE and COALESCEC treat missing values as the R functions do", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_missing_num(NULL::DOUBLE) AS mn1,
       sas_fn_missing_num(0.0) AS mn2,
       sas_fn_missing_num(-0.0) AS mn3,
       sas_fn_missing_chr('') AS mc1,
       sas_fn_missing_chr('   ') AS mc2,
       sas_fn_missing_chr(' a') AS mc3,
       sas_fn_missing_chr(NULL::VARCHAR) AS mc4,
       sas_fn_n([1.0, NULL::DOUBLE, 3.0]) AS n1,
       sas_fn_n([NULL::DOUBLE, NULL::DOUBLE]) AS n2,
       sas_fn_nmiss([1.0, NULL::DOUBLE, 3.0]) AS nm1,
       sas_fn_nmiss([1.0, 2.0]) AS nm2,
       sas_fn_coalesce([NULL::DOUBLE, 2.0, 3.0]) AS c1,
       sas_fn_coalesce([NULL::DOUBLE, NULL::DOUBLE]) AS c2,
       sas_fn_coalesce([-0.0::DOUBLE, 1.0]) AS c3,
       sas_fn_coalescec(['', '   ', ' a ', 'b']) AS cc1,
       sas_fn_coalescec(['', ' ']) AS cc2"
  )
  expect_identical(c(r$mn1$value, r$mn2$value, r$mn3$value), c(1, 0, 0))
  expect_identical(c(r$mc1$value, r$mc2$value, r$mc3$value, r$mc4$value), c(1, 1, 0, 1))
  expect_identical(c(r$n1$value, r$n2$value, r$nm1$value, r$nm2$value), c(2, 0, 1, 0))
  expect_identical(r$c1$value, 2)
  expect_true(is.na(r$c2$value) && !r$c2$invalid)
  expect_identical(dbl_hex16(r$c3$value), "8000000000000000")
  expect_identical(r$cc1$value, " a ")
  expect_identical(r$cc2$value, "")
})

test_that("SUM, MIN and MAX preserve signed zero rules and flag SUM overflow", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_sum([1.0, NULL::DOUBLE, 3.0]) AS s1,
       sas_fn_sum([NULL::DOUBLE, NULL::DOUBLE]) AS s2,
       sas_fn_sum([-0.0::DOUBLE, -0.0::DOUBLE]) AS s3,
       sas_fn_sum([NULL::DOUBLE, -0.0::DOUBLE]) AS s4,
       sas_fn_sum([1e308::DOUBLE, 1e308::DOUBLE]) AS s5,
       sas_fn_min([1.0, 5.0, 3.0]) AS mn1,
       sas_fn_min([NULL::DOUBLE, NULL::DOUBLE]) AS mn2,
       sas_fn_min([-0.0::DOUBLE, 0.0::DOUBLE]) AS mn3,
       sas_fn_min([0.0::DOUBLE, -0.0::DOUBLE]) AS mn4,
       sas_fn_max([1.0, 5.0, 3.0]) AS mx1,
       sas_fn_max([NULL::DOUBLE, NULL::DOUBLE]) AS mx2,
       sas_fn_max([-0.0::DOUBLE, 0.0::DOUBLE]) AS mx3,
       sas_fn_max([0.0::DOUBLE, -0.0::DOUBLE]) AS mx4"
  )
  expect_identical(r$s1$value, 4)
  expect_false(r$s1$invalid)
  expect_true(is.na(r$s2$value))
  expect_false(r$s2$invalid)
  expect_identical(dbl_hex16(r$s3$value), "8000000000000000")
  expect_identical(dbl_hex16(r$s4$value), "0000000000000000")
  expect_true(is.na(r$s5$value))
  expect_true(r$s5$invalid)

  expect_identical(r$mn1$value, 1)
  expect_true(is.na(r$mn2$value) && !r$mn2$invalid)
  expect_identical(dbl_hex16(r$mn3$value), "8000000000000000")
  expect_identical(dbl_hex16(r$mn4$value), "0000000000000000")

  expect_identical(r$mx1$value, 5)
  expect_true(is.na(r$mx2$value) && !r$mx2$invalid)
  expect_identical(dbl_hex16(r$mx3$value), "8000000000000000")
  expect_identical(dbl_hex16(r$mx4$value), "0000000000000000")
})

test_that("ABS, SIGN, FLOOR, CEIL, INT and MOD match fuzz, domain and signed-zero semantics", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_abs(-3.5) AS a1,
       sas_fn_abs(-0.0::DOUBLE) AS a2,
       sas_fn_abs(NULL::DOUBLE) AS a3,
       sas_fn_sign(-3.0) AS sg1,
       sas_fn_sign(-0.0::DOUBLE) AS sg2,
       sas_fn_sign(2.5) AS sg3,
       sas_fn_floor(2.7) AS f1,
       sas_fn_floor(-2.7) AS f2,
       sas_fn_floor(3.0 - 1e-13) AS f3,
       sas_fn_floor(-0.0::DOUBLE) AS f4,
       sas_fn_ceil(2.1) AS ce1,
       sas_fn_ceil(-2.7) AS ce2,
       sas_fn_ceil(0.0::DOUBLE) AS ce3,
       sas_fn_int(2.7) AS i1,
       sas_fn_int(-2.7) AS i2,
       sas_fn_int(3.0 - 1e-13) AS i3,
       sas_fn_int(-3.0 + 1e-13) AS i4,
       sas_fn_int(-0.5) AS i5,
       sas_fn_int(0.0::DOUBLE) AS i6,
       sas_fn_mod(10.0, 3.0) AS m1,
       sas_fn_mod(-10.0, 3.0) AS m2,
       sas_fn_mod(5.5, 2.0) AS m3,
       sas_fn_mod(0.3, 0.1) AS m4,
       sas_fn_mod(-1.0, 1.0) AS m5,
       sas_fn_mod(10.0, 0.0) AS m6,
       sas_fn_mod(10.0, 0.3) AS m7,
       sas_fn_mod(10.5, 0.1) AS m8"
  )
  expect_identical(r$a1$value, 3.5)
  expect_identical(dbl_hex16(r$a2$value), "0000000000000000")
  expect_true(is.na(r$a3$value) && !r$a3$invalid)
  expect_identical(c(r$sg1$value, r$sg2$value, r$sg3$value), c(-1, 0, 1))
  expect_identical(dbl_hex16(r$sg2$value), "0000000000000000")
  expect_identical(c(r$f1$value, r$f2$value, r$f3$value), c(2, -3, 3))
  expect_identical(dbl_hex16(r$f4$value), "0000000000000000")
  expect_identical(c(r$ce1$value, r$ce2$value), c(3, -2))
  expect_identical(dbl_hex16(r$ce3$value), "8000000000000000")
  expect_identical(c(r$i1$value, r$i2$value, r$i3$value, r$i4$value), c(2, -2, 3, -3))
  expect_identical(dbl_hex16(r$i5$value), "8000000000000000")
  expect_identical(dbl_hex16(r$i6$value), "8000000000000000")

  expect_identical(c(r$m1$value, r$m2$value, r$m3$value, r$m4$value), c(1, -1, 1.5, 0))
  expect_false(any(c(r$m1$invalid, r$m2$invalid, r$m3$invalid, r$m4$invalid)))
  expect_identical(dbl_hex16(r$m5$value), "8000000000000000")
  expect_true(is.na(r$m6$value) && r$m6$invalid)
  expect_true(is.na(r$m7$value) && r$m7$invalid)
  expect_true(is.na(r$m8$value) && r$m8$invalid)
})

test_that("UPCASE, LOWCASE, STRIP, TRIM, LEFT, LENGTH, LENGTHN and INDEX give the R function results", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_upcase('abc Def') AS u1,
       sas_fn_upcase('àb') AS u2,
       sas_fn_lowcase('ABC def') AS lo1,
       sas_fn_lowcase('ÀB') AS lo2,
       sas_fn_strip('  a b  ') AS st1,
       sas_fn_strip('   ') AS st2,
       sas_fn_trim('abc  ') AS tr1,
       sas_fn_trim('   ') AS tr2,
       sas_fn_left('  ab  ') AS lf1,
       sas_fn_left('   ') AS lf2,
       sas_fn_length('abc  ') AS ln1,
       sas_fn_length('') AS ln2,
       sas_fn_length('   ') AS ln3,
       sas_fn_lengthn('abc  ') AS lnn1,
       sas_fn_lengthn('') AS lnn2,
       sas_fn_lengthn('   ') AS lnn3,
       sas_fn_index('abcabc', 'bc') AS ix1,
       sas_fn_index('abc', ' ') AS ix2,
       sas_fn_index(' ', ' ') AS ix3,
       sas_fn_index('àbc', 'b') AS ix4,
       sas_fn_lengthn('àb  ') AS lnn_utf8"
  )
  expect_identical(r$u1$value, "ABC DEF")
  expect_false(r$u1$invalid)
  expect_true(is.na(r$u2$value) && r$u2$invalid)
  expect_identical(r$lo1$value, "abc def")
  expect_false(r$lo1$invalid)
  expect_true(is.na(r$lo2$value) && r$lo2$invalid)
  expect_identical(r$st1, "a b")
  expect_identical(r$st2, "")
  expect_identical(r$tr1, "abc")
  expect_identical(r$tr2, " ")
  expect_identical(r$lf1, "ab    ")
  expect_identical(r$lf2, "   ")
  expect_identical(c(r$ln1, r$ln2, r$ln3), c(3, 1, 1))
  expect_identical(c(r$lnn1, r$lnn2, r$lnn3), c(3, 0, 0))
  expect_identical(c(r$ix1, r$ix2, r$ix3, r$ix4), c(2, 0, 1, 3))
  expect_identical(r$lnn_utf8, 3)
})

test_that("date and time macros match calendar boundaries, leap skips and invalid flags", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_year(0.0) AS y0,
       sas_fn_year(-138061.0) AS y_min,
       sas_fn_year(6589335.0) AS y_max,
       sas_fn_year(6589336.0) AS y_over,
       sas_fn_year(1e300::DOUBLE) AS y_huge,
       sas_fn_month(23450.0) AS m1,
       sas_fn_day(23450.0) AS d1,
       sas_fn_day(6589335.0) AS d_max,
       sas_fn_qtr(23450.0) AS q1,
       sas_fn_weekday(0.0) AS wd0,
       sas_fn_weekday(23452.0) AS wd_sun,
       sas_fn_weekday(-138061.0) AS wd_early,
       sas_fn_weekday(1e300::DOUBLE) AS wd_huge,
       sas_fn_mdy(3.0, 15.0, 2024.0) AS mdy1,
       sas_fn_mdy(1.0, 1.0, 39.0) AS mdy39,
       sas_fn_mdy(1.0, 1.0, 40.0) AS mdy40,
       sas_fn_mdy(12.0, 31.0, 20000.0) AS mdy_max,
       sas_fn_mdy(2.0, 30.0, 2024.0) AS mdy_bad,
       sas_fn_mdy(1e300::DOUBLE, 1.0, 2024.0) AS mdy_huge,
       sas_fn_datepart(-0.0::DOUBLE) AS dp0,
       sas_fn_datepart(-1.0) AS dp_neg,
       sas_fn_datepart(1e15::DOUBLE) AS dp_bad,
       sas_fn_timepart(-0.0::DOUBLE) AS tp0,
       sas_fn_timepart(-1.0) AS tp_neg,
       sas_fn_hour(37815.0) AS hr1,
       sas_fn_hour(-1.0) AS hr_neg,
       sas_fn_hour(1e300::DOUBLE) AS hr_bad,
       sas_fn_minute(37815.0) AS mn1,
       sas_fn_minute(-0.0::DOUBLE) AS mn0,
       sas_fn_second(37815.5) AS sc1,
       sas_fn_second(-0.0::DOUBLE) AS sc0"
  )
  expect_identical(r$y0$value, 1960)
  expect_false(r$y0$invalid)
  expect_identical(r$y_min$value, 1582)
  expect_identical(r$y_max$value, 20000)
  expect_true(is.na(r$y_over$value) && r$y_over$invalid)
  expect_true(is.na(r$y_huge$value) && r$y_huge$invalid)
  expect_identical(c(r$m1$value, r$d1$value, r$d_max$value, r$q1$value), c(3, 15, 31, 1))
  expect_identical(c(r$wd0$value, r$wd_sun$value), c(6, 1))
  expect_false(r$wd0$invalid || r$wd_sun$invalid)
  expect_true(is.na(r$wd_early$value) && r$wd_early$invalid)
  expect_true(is.na(r$wd_huge$value) && r$wd_huge$invalid)

  expect_identical(r$mdy1$value, 23450)
  expect_identical(r$mdy39$value, 28855)
  expect_identical(r$mdy40$value, -7305)
  expect_identical(r$mdy_max$value, 6589335)
  expect_true(is.na(r$mdy_bad$value) && r$mdy_bad$invalid)
  expect_true(is.na(r$mdy_huge$value) && r$mdy_huge$invalid)

  expect_identical(dbl_hex16(r$dp0$value), "0000000000000000")
  expect_identical(r$dp_neg$value, -1)
  expect_true(is.na(r$dp_bad$value) && r$dp_bad$invalid)
  expect_identical(dbl_hex16(r$tp0$value), "0000000000000000")
  expect_identical(r$tp_neg$value, 86399)

  expect_identical(c(r$hr1$value, r$hr_neg$value), c(10, 23))
  expect_true(is.na(r$hr_bad$value) && r$hr_bad$invalid)
  expect_identical(r$mn1$value, 30)
  expect_identical(dbl_hex16(r$mn0$value), "8000000000000000")
  expect_identical(r$sc1$value, 15.5)
  expect_identical(dbl_hex16(r$sc0$value), "8000000000000000")
})

test_that("FLOORZ, CEILZ, INTZ, DIVIDE, RANGE, MEAN, GCD and LCM give the R function results", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_floorz(-0.0::DOUBLE) AS flz0,
       sas_fn_floorz(2.7) AS flz1,
       sas_fn_ceilz(-0.5) AS clz0,
       sas_fn_ceilz(2.1) AS clz1,
       sas_fn_intz(-0.5) AS iz0,
       sas_fn_intz(2.9) AS iz1,
       sas_fn_divide(10.0, 4.0) AS d1,
       sas_fn_divide(0.0, 0.0) AS d2,
       sas_fn_divide(1.0, 0.0) AS d3,
       sas_fn_range([1.0, 5.0, NULL::DOUBLE, -2.0]) AS rg1,
       sas_fn_mean([1.0, NULL::DOUBLE, 3.0]) AS mn1,
       sas_fn_mean([-0.0::DOUBLE, 0.0::DOUBLE]) AS mn0,
       sas_fn_gcd([12.0, 18.0, 30.0]) AS g1,
       sas_fn_lcm([4.0, 6.0, 10.0]) AS l1,
       sas_fn_cmiss_num([1.0, NULL::DOUBLE, NULL::DOUBLE]) AS cm1,
       sas_fn_cmiss_chr(['a', '', '   ']) AS cm2"
  )
  expect_identical(dbl_hex16(r$flz0$value), "8000000000000000")
  expect_identical(r$flz1$value, 2)
  expect_identical(dbl_hex16(r$clz0$value), "8000000000000000")
  expect_identical(r$clz1$value, 3)
  expect_identical(dbl_hex16(r$iz0$value), "8000000000000000")
  expect_identical(r$iz1$value, 2)
  expect_identical(r$d1$value, 2.5)
  expect_true(is.na(r$d1$miss_code))
  expect_true(is.na(r$d2$value) && identical(as.integer(r$d2$miss_code), 1L))
  expect_true(is.na(r$d3$value) && identical(as.integer(r$d3$miss_code), 10L))
  expect_identical(r$rg1$value, 7)
  expect_identical(r$mn1$value, 2)
  expect_identical(dbl_hex16(r$mn0$value), "8000000000000000")
  expect_identical(r$g1$value, 6)
  expect_identical(r$l1$value, 60)
  expect_identical(c(r$cm1$value, r$cm2$value), c(2, 2))
})

test_that("bitwise, selection, order and Julian date-time macros give the R function results", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_band(15.0, 6.0) AS ba,
       sas_fn_bor(12.0, 5.0) AS bo,
       sas_fn_bxor(15.0, 6.0) AS bx,
       sas_fn_bnot(0.0) AS bn,
       sas_fn_blshift(1.0, 31.0) AS bl,
       sas_fn_brshift(2147483648.0, 31.0) AS br,
       sas_fn_ifc(1.0, 'Y', 'N') AS ic1,
       sas_fn_ifc(NULL::DOUBLE, 'Y', 'N', 'M') AS ic2,
       sas_fn_ifn(0.0, 10.0, 20.0) AS in1,
       sas_fn_ifn(NULL::DOUBLE, 10.0, 20.0, -1.0) AS in2,
       sas_fn_whichn(20.0, [10.0, 20.0, 30.0]) AS wn,
       sas_fn_whichc('b', ['a ', 'b  ', 'c']) AS wc,
       sas_fn_choosen(-1.0, [10.0, 20.0, 30.0]) AS cn,
       sas_fn_choosec(2.0, ['a', 'b', 'c']) AS cc,
       sas_fn_largest(2.0, [1.0, 5.0, 3.0]) AS lg,
       sas_fn_smallest(2.0, [1.0, 5.0, 3.0]) AS sm,
       sas_fn_ordinal(2.0, [3.0, NULL::DOUBLE, 1.0]) AS od,
       sas_fn_hms(1.0, 2.0, 3.0) AS h1,
       sas_fn_dhms(1.0, 1.0, 0.0, 0.0) AS dh1,
       sas_fn_datejul(2024075.0) AS dj,
       sas_fn_juldate(23450.0) AS jd,
       sas_fn_juldate7(23450.0) AS jd7"
  )
  expect_identical(
    c(r$ba$value, r$bo$value, r$bx$value, r$bn$value, r$bl$value, r$br$value),
    c(6, 13, 9, 4294967295, 2147483648, 1)
  )
  expect_identical(c(r$ic1$value, r$ic2$value), c("Y", "M"))
  expect_identical(c(r$in1$value, r$in2$value), c(20, -1))
  expect_identical(c(r$wn$value, r$wc$value), c(2, 2))
  expect_identical(r$cn$value, 30)
  expect_identical(r$cc$value, "b")
  expect_identical(c(r$lg$value, r$sm$value, r$od$value), c(3, 3, 1))
  expect_identical(
    c(r$h1$value, r$dh1$value, r$dj$value, r$jd$value, r$jd7$value),
    c(3723, 90000, 23450, 24075, 2024075)
  )
})

test_that("extended character, CAT*, SUBSTR, COUNT, VERIFY, INDEXC and ANY/NOT macros work", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_trimn('abc  ') AS tn,
       sas_fn_right('ab  ') AS rt,
       sas_fn_lengthc('ab  ') AS lc,
       sas_fn_klength('àb  ') AS kl,
       sas_fn_first('abc') AS fi,
       sas_fn_char('abc', 2.0) AS ch,
       sas_fn_reverse('abc') AS rv,
       sas_fn_repeat('ab', 2.0) AS rp,
       sas_fn_compbl('a   b  c') AS cb,
       sas_fn_dequote('''it''''s''') AS dq,
       sas_fn_quote('a\"b') AS qt,
       sas_fn_rank('A') AS rk,
       sas_fn_byte(65.0) AS bt,
       sas_fn_tranwrd('ab cd ab', 'ab', 'X') AS tw,
       sas_fn_transtrn('ab cd ab', 'ab', '') AS ts,
       sas_fn_substr('abcdef', 2.0, 3.0) AS sb1,
       sas_fn_substr('abcdef', 2.0, 10.0) AS sb2,
       sas_fn_substrn('abcdef', 2.0, 3.0) AS sn1,
       sas_fn_ksubstr('abcdef', 2.0, 3.0) AS ks1,
       sas_fn_ksubstr('àbcdef', 2.0, 3.0) AS ks_wide,
       sas_fn_cats([' a ', ' b ']) AS cs,
       sas_fn_catt([' a ', ' b ']) AS ct,
       sas_fn_cat([' a ', ' b']) AS ca,
       sas_fn_catx('-', [' a ', ' ', ' b ']) AS cx,
       sas_fn_catx('/', ['abc', 'def'], 4.0) AS cx_ov,
       sas_fn_cats(['abc', 'def'], 4.0) AS cs_ov,
       sas_fn_catt(['abc', 'def'], 4.0) AS ct_ov,
       sas_fn_cat(['abc', 'def'], 4.0) AS ca_ov,
       sas_fn_count('abABab', 'ab', 'i') AS cnt,
       sas_fn_verify('ab1cd', ['abcd']) AS vf,
       sas_fn_indexc('ab1cd', ['0123456789']) AS ixc,
       sas_fn_anydigit('ab12cd') AS ad1,
       sas_fn_anydigit('ab12cd', -3.0) AS ad2,
       sas_fn_notalpha('ab12cd') AS na1,
       sas_fn_anypunct('a!b') AS ap1,
       sas_fn_notspace('  x ') AS ns1"
  )
  expect_identical(r$tn$value, "abc")
  expect_identical(r$rt, "  ab")
  expect_identical(c(r$lc, r$kl), c(4, 2))
  expect_identical(r$fi$value, "a")
  expect_identical(r$ch$value, "b")
  expect_identical(r$rv$value, "cba")
  expect_identical(r$rp$value, "ababab")
  expect_identical(r$cb, "a b c")
  expect_identical(r$dq$value, "it's")
  expect_identical(r$qt$value, "\"a\"\"b\"")
  expect_identical(r$rk$value, 65)
  expect_identical(r$bt$value, "A")
  expect_identical(r$tw$value, "X cd X")
  expect_identical(r$ts$value, " cd ")
  expect_identical(r$sb1$value, "bcd")
  expect_false(r$sb1$invalid)
  expect_identical(r$sb2$value, "bcdef")
  expect_true(r$sb2$invalid)
  expect_identical(r$sn1$value, "bcd")
  expect_identical(r$ks1$value, "bcd")
  expect_false(r$ks1$invalid)
  expect_true(r$ks_wide$invalid)
  expect_identical(
    c(r$cs$value, r$ct$value, r$ca$value, r$cx$value),
    c("ab", " a b", " a  b", "a-b")
  )
  expect_true(r$cx_ov$value == "" && r$cx_ov$invalid)
  expect_true(r$cs_ov$value == "" && r$cs_ov$invalid)
  expect_true(r$ct_ov$value == "" && r$ct_ov$invalid)
  expect_true(r$ca_ov$value == "" && r$ca_ov$invalid)
  expect_identical(c(r$cnt$value, r$vf$value, r$ixc$value), c(3, 3, 3))
  expect_identical(
    c(r$ad1$value, r$ad2$value, r$na1$value, r$ap1$value, r$ns1$value),
    c(3, 3, 3, 2, 3)
  )
})

test_that("sql_macro_finalize() decodes special missing codes and repairs sparse invalid rows", {
  con <- local_duck_macros()

  # Plain vector passthrough
  expect_identical(sql_macro_finalize("ABS", c(1, 2, 3)), c(1, 2, 3))

  # DIVIDE: {value, miss_code, invalid} handles .I/.M AND special-missing / subnormal rows
  df_div <- data.frame(
    a = c(10, 0, 1, -1, 1e300, sas_missing("A")),
    b = c(4, 0, 0, 0, 1e-300, 2)
  )
  duckdb::duckdb_register(con, "_div", df_div, overwrite = TRUE)
  res_div <- DBI::dbGetQuery(
    con,
    "SELECT sas_fn_divide(a, b) AS res FROM _div"
  )$res
  out_div <- sql_macro_finalize("DIVIDE", res_div, args = list(df_div$a, df_div$b))
  expect_identical(out_div[1L], 2.5)
  expect_identical(sas_miss_code(out_div), c(NA_integer_, 1L, 10L, 14L, 10L, 2L))

  # Sparse invalid rows: MDY evaluates only invalid row via R fn_policy (writes NOTE / NA)
  df_mdy <- data.frame(m = c(3, 2, 12), d = c(15, 30, 31), y = c(2024, 2024, 2024))
  duckdb::duckdb_register(con, "_mdy", df_mdy, overwrite = TRUE)
  res_mdy <- DBI::dbGetQuery(
    con,
    "SELECT sas_fn_mdy(m, d, y) AS res FROM _mdy"
  )$res
  out_mdy <- suppressWarnings(sql_macro_finalize(
    "MDY",
    res_mdy,
    args = list(df_mdy$m, df_mdy$d, df_mdy$y)
  ))
  expect_identical(out_mdy, c(23450, NA_real_, 23741))

  # Sparse non-ASCII rows: UPCASE evaluates only non-ASCII row via R
  df_up <- data.frame(
    x = c("abc", "àb", "def"),
    stringsAsFactors = FALSE
  )
  duckdb::duckdb_register(con, "_up", df_up, overwrite = TRUE)
  res_up <- DBI::dbGetQuery(con, "SELECT sas_fn_upcase(x) AS res FROM _up")$res
  out_up <- sql_macro_finalize("UPCASE", res_up, args = list(df_up$x))
  expect_identical(out_up, c("ABC", "ÀB", "DEF"))

  # Domain gate: WEEKDAY(-138061) triggers sasonr_strict_error in strict mode
  df_wd <- data.frame(x = c(0, -138061))
  duckdb::duckdb_register(con, "_wd", df_wd, overwrite = TRUE)
  res_wd <- DBI::dbGetQuery(con, "SELECT sas_fn_weekday(x) AS res FROM _wd")$res
  expect_error(
    rlang::with_options(
      sasonr.strict = TRUE,
      sql_macro_finalize("WEEKDAY", res_wd, args = list(df_wd$x))
    ),
    class = "sasonr_strict_error"
  )

  # Parameter forwarding: .at for non-policy MEAN overflow and .len for CATS
  ses <- sas_session()
  on.exit(ses$close(), add = TRUE)
  old_ses <- .active$session
  old_rt <- .active$rt
  rt <- new_rt_state()
  .active$session <- ses
  .active$rt <- rt
  # (bound by hand: the function layer's diagnostics sink follows the binding)
  fn_sink_use(fn_sink_engine())
  on.exit(
    {
      .active$session <- old_ses
      .active$rt <- old_rt
      fn_sink_use(if (!is.null(old_ses)) fn_sink_engine())
    },
    add = TRUE
  )
  df_mn <- data.frame(a = 1e308, b = 1e308)
  duckdb::duckdb_register(con, "_mn_ov", df_mn, overwrite = TRUE)
  res_mn <- DBI::dbGetQuery(con, "SELECT sas_fn_mean([a, b]) AS res FROM _mn_ov")$res
  out_mn <- sql_macro_finalize("MEAN", res_mn, args = list(df_mn$a, df_mn$b), .at = c(1L, 1L))
  expect_true(is.na(out_mn))
  expect_true(length(rt$notes) >= 1L)

  df_cat <- data.frame(a = "abc", b = "def", stringsAsFactors = FALSE)
  duckdb::duckdb_register(con, "_cat_ov", df_cat, overwrite = TRUE)
  res_cat <- DBI::dbGetQuery(con, "SELECT sas_fn_cats([a, b], 4.0) AS res FROM _cat_ov")$res
  out_cat <- sql_macro_finalize(
    "CATS",
    res_cat,
    args = list(df_cat$a, df_cat$b),
    .at = c(1L, 1L),
    .len = 4L
  )
  expect_identical(out_cat, "")
})

test_that("special missing values, signed zeros and multi-row batches keep each row's own result", {
  con <- local_duck_macros()

  # special missing values (.A, .B, ._) flagged invalid and finalized identically to R
  a <- c(1.0, NA_real_, sas_missing("A"), sas_missing("B"), sas_missing("_"))
  b <- c(5.0, 5.0, 5.0, 5.0, 5.0)
  df <- data.frame(row_id = seq_along(a), a = a, b = b)
  duckdb::duckdb_register(con, "_h1", df, overwrite = TRUE)
  q <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_missing_num(a) AS m,
       sas_fn_n([a, b]) AS n,
       sas_fn_max([a, b]) AS mx,
       sas_fn_sum([a, b]) AS s,
       sas_fn_coalesce([a, b]) AS c
     FROM _h1 ORDER BY row_id"
  )
  expect_identical(sql_macro_finalize("MISSING", q$m, list(a)), c(0, 1, 1, 1, 1))
  expect_identical(sql_macro_finalize("N", q$n, list(a, b)), c(2, 1, 1, 1, 1))
  expect_identical(sql_macro_finalize("MAX", q$mx, list(a, b)), c(5, 5, 5, 5, 5))
  expect_identical(sql_macro_finalize("SUM", q$s, list(a, b)), c(6, 5, 5, 5, 5))
  expect_identical(sql_macro_finalize("COALESCE", q$c, list(a, b)), c(1, 5, 5, 5, 5))

  # multi-row table mixing +0.0, -0.0, .A, .B preserves signed zero and payloads per row
  z <- c(0.0, -0.0, 0.0, -0.0)
  df2 <- data.frame(row_id = 1:4, z = z, x1 = rep(5.0, 4L), x2 = rep(9.0, 4L))
  duckdb::duckdb_register(con, "_h2", df2, overwrite = TRUE)
  q2 <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_mean([z]) AS mn,
       sas_fn_sum([z]) AS sm,
       sas_fn_largest(3.0, [x1, z, x2]) AS lg
     FROM _h2 ORDER BY row_id"
  )
  want_hex <- c("0000000000000000", "8000000000000000", "0000000000000000", "8000000000000000")
  expect_identical(dbl_hex16(q2$mn$value), want_hex)
  expect_identical(dbl_hex16(q2$sm$value), want_hex)
  expect_identical(dbl_hex16(q2$lg$value), want_hex)

  # EXPLAIN must have ZERO DELIM_JOIN / DELIM_GET on all macros
  exp_txt <- paste(
    DBI::dbGetQuery(
      con,
      "EXPLAIN SELECT sas_fn_mean([z]), sas_fn_sum([z]), sas_fn_largest(3.0, [x1, z, x2]),
                      sas_fn_mdy(3.0, 15.0, 2024.0), sas_fn_juldate(z), sas_fn_gcd([x1, x2]),
                      sas_fn_lcm([x1, x2]), sas_fn_verify('abc', ['ab']), sas_fn_indexc('abc', ['b'])
       FROM _h2"
    )$explain_value,
    collapse = "\n"
  )
  expect_false(grepl("DELIM[_ ]?(JOIN|GET)", exp_txt, ignore.case = TRUE))
})

test_that("non-ASCII text, BYTE(0), subnormal numbers, negative bitwise fractions and missing arguments go back to R", {
  con <- local_duck_macros()

  # non-ASCII, BYTE(0), subnormals all flag invalid = TRUE and match R strict gates
  df_h3 <- data.frame(
    x_chr = "\u00e9",
    x_zero = 0.0,
    x_sub = 5e-324,
    x_negf = -0.5,
    x_na = NA_real_,
    stringsAsFactors = FALSE
  )
  duckdb::duckdb_register(con, "_h3", df_h3, overwrite = TRUE)
  q3 <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_rank(x_chr) AS rk,
       sas_fn_first(x_chr) AS fi,
       sas_fn_trimn(x_chr) AS tn,
       sas_fn_dequote(x_chr) AS dq,
       sas_fn_quote(x_chr) AS qt,
       sas_fn_missing_chr(x_chr) AS mc,
       sas_fn_whichc(x_chr, ['a']) AS wc,
       sas_fn_coalescec([x_chr]) AS cc,
       sas_fn_choosec(1.0, [x_chr]) AS chc,
       sas_fn_byte(x_zero) AS b0,
       sas_fn_abs(x_sub) AS ab_sub,
       sas_fn_year(x_sub) AS yr_sub,
       sas_fn_bnot(x_negf) AS bn_negf,
       sas_fn_band(x_negf, 1.0) AS ba_negf,
       sas_fn_blshift(1.0, x_negf) AS bl_negf,
       sas_fn_year(x_na) AS yr_na,
       sas_fn_sign(x_na) AS sg_na,
       sas_fn_byte(x_na) AS bt_na,
       sas_fn_range([x_na, x_na]) AS rg_na
     FROM _h3"
  )
  expect_true(all(vapply(q3, function(col) isTRUE(col$invalid[1L]), logical(1))))

  expect_error(
    rlang::with_options(
      sasonr.strict = TRUE,
      sql_macro_finalize("RANK", q3$rk, list(df_h3$x_chr))
    ),
    class = "sasonr_strict_error"
  )
  expect_error(
    rlang::with_options(
      sasonr.strict = TRUE,
      sql_macro_finalize("BYTE", q3$b0, list(df_h3$x_zero))
    ),
    class = "sasonr_strict_error"
  )
  expect_error(
    rlang::with_options(
      sasonr.strict = TRUE,
      sql_macro_finalize("ABS", q3$ab_sub, list(df_h3$x_sub))
    ),
    class = "sasonr_unsupported"
  )

  # BNOT(-0.5) finalizes to NA with warning/NOTE matching R
  expect_true(is.na(suppressWarnings(sql_macro_finalize("BNOT", q3$bn_negf, list(df_h3$x_negf)))))

  # missing-argument mv NOTE recorded inside session
  ses <- sas_session()
  on.exit(ses$close(), add = TRUE)
  old_ses <- .active$session
  old_rt <- .active$rt
  rt <- new_rt_state()
  .active$session <- ses
  .active$rt <- rt
  # (bound by hand: the function layer's diagnostics sink follows the binding)
  fn_sink_use(fn_sink_engine())
  on.exit(
    {
      .active$session <- old_ses
      .active$rt <- old_rt
      fn_sink_use(if (!is.null(old_ses)) fn_sink_engine())
    },
    add = TRUE
  )
  expect_true(is.na(sql_macro_finalize("YEAR", q3$yr_na, list(df_h3$x_na), .at = c(1L, 1L))))
  expect_identical(as.integer(sum(log_places_get(rt, "mv.generated"))), 1L)
})

test_that("VERIFY and INDEXC treat pattern characters literally", {
  con <- local_duck_macros()

  # RE2 metacharacters: ], [, -, ^, \, empty chars, empty x
  r <- DBI::dbGetQuery(
    con,
    "SELECT
       sas_fn_verify('[]-^\\a', ['[]-^\\']) AS v_meta,
       sas_fn_indexc('abc]d', ['[]-^\\']) AS i_meta,
       sas_fn_verify('abc', ['']) AS v_empty_set,
       sas_fn_indexc('abc', ['']) AS i_empty_set,
       sas_fn_verify('', ['a']) AS v_empty_x,
       sas_fn_indexc('', ['a']) AS i_empty_x"
  )
  expect_identical(r$v_meta$value, 6)
  expect_identical(r$i_meta$value, 4)
  expect_identical(r$v_empty_set$value, 1)
  expect_identical(r$i_empty_set$value, 0)
  expect_identical(r$v_empty_x$value, 0)
  expect_identical(r$i_empty_x$value, 0)

  df <- data.frame(s = paste0(strrep("a", 32000L), "Z"), stringsAsFactors = FALSE)
  duckdb::duckdb_register(con, "_lin", df, overwrite = TRUE)
  r <- DBI::dbGetQuery(
    con,
    "SELECT sas_fn_verify(s, ['abc']) AS vf, sas_fn_indexc(s, ['XYZ']) AS ixc FROM _lin"
  )
  expect_identical(r$vf$value, 32001)
  expect_identical(r$ixc$value, 32001)
})

test_that("VERIFY and INDEXC run in linear time", {
  skip_if_not_perf()
  con <- local_duck_macros()
  # a string 4 times as long takes far less than 16 times as long
  # (faster of two runs each)
  lin_time <- function(n) {
    df <- data.frame(s = paste0(strrep("a", n), "Z"), stringsAsFactors = FALSE)
    duckdb::duckdb_register(con, "_lin", df, overwrite = TRUE)
    q <- "SELECT sas_fn_verify(s, ['abc']) AS vf, sas_fn_indexc(s, ['XYZ']) AS ixc FROM _lin"
    t <- vapply(1:2, function(i) system.time(r <- DBI::dbGetQuery(con, q))[["elapsed"]], 0)
    max(min(t), 0.002)
  }
  expect_lt(lin_time(128000L) / lin_time(32000L), 10)
})

test_that("SUM, MIN and MAX of two or three arguments match their list forms", {
  con <- local_duck_macros()
  df <- data.frame(
    a = c(1, NA, -0, 0, NA, 1e308, 2, NA),
    b = c(2, 3, 0, -0, NA, 1e308, NA, NA),
    c = c(-1, NA, NA, -0, 5, 1, 2, NA)
  )
  duckdb::duckdb_register(con, "t3", df)
  for (f in c("sum", "min", "max")) {
    q <- sprintf(
      "SELECT %1$s([a, b]) AS l2, %1$s(a, b) AS s2, %1$s([a, b, c]) AS l3, %1$s(a, b, c) AS s3 FROM t3",
      paste0("sas_fn_", f)
    )
    r <- DBI::dbGetQuery(con, q)
    expect_identical(r$s2, r$l2)
    expect_identical(r$s3, r$l3)
    # the sign of a zero is kept: the first of equal values wins
    expect_identical(1 / r$s2$value[3:4], 1 / r$l2$value[3:4])
  }
})

test_that("YEAR, MONTH and DAY of the first and last supported days and of 1 March 4000", {
  con <- local_duck_macros()
  r <- DBI::dbGetQuery(
    con,
    "SELECT sas_fn_year(d) AS y, sas_fn_month(d) AS m, sas_fn_day(d) AS dd
     FROM (VALUES (-138061.0), (0.0), (-0.5), (745154.0), (6589335.0)) v(d)"
  )
  expect_identical(r$y$value, c(1582, 1960, 1959, 4000, 20000))
  expect_identical(r$m$value, c(1, 1, 12, 3, 12))
  expect_identical(r$dd$value, c(1, 1, 31, 1, 31))
})

test_that("sql_macro_finalize() decodes ._ and .A-.Z mixed in one column", {
  res <- data.frame(
    value = c(1, NA, NA, NA, NA, NA),
    miss_code = c(NA, 0L, 2L, 1L, 27L, 0L)
  )
  out <- sql_macro_finalize("DIVIDE", res)
  expect_identical(out[1L], 1)
  expect_identical(sas_miss_code(out), c(NA, 0L, 2L, 1L, 27L, 0L))
})
