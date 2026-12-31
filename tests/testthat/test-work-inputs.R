# R data frames given as WORK members: the column types sasonr accepts and the
# variable names (prepare_work()).

work_of <- function(df) {
  s <- sas_session(work = list(d = df))
  on.exit(sas_session_close(s))
  list(data = get("d", envir = s$work), meta = sas_meta(s)$d)
}

test_that("T7: character and double columns are taken as they are", {
  w <- work_of(data.frame(c = c("a", "bcd"), x = c(1.5, NA)))
  expect_identical(w$data$c, c("a  ", "bcd"))
  expect_identical(w$data$x, c(1.5, NA))
  expect_identical(
    stats::setNames(as.list(w$meta@types), w$meta@names),
    list(c = "char", x = "num")
  )
})

test_that("T7: integer columns become doubles", {
  w <- work_of(data.frame(i = c(1L, NA, -3L)))
  expect_identical(w$data$i, c(1, NA, -3))
  expect_identical(descriptor_value(w$meta, "types", "i"), "num")
})

test_that("T7: logical columns fail loud", {
  expect_error(work_of(data.frame(b = c(TRUE, FALSE))), class = "sasonr_input_error")
  expect_error(work_of(data.frame(b = c(NA, NA))), class = "sasonr_input_error")
})

test_that("T7: an all-missing logical column with sasonr.type takes that type", {
  b <- c(NA, NA)
  attr(b, "sasonr.type") <- "char"
  w <- work_of(tibble::tibble(b = b, n = structure(c(NA, NA), sasonr.type = "num")))
  expect_identical(w$data$b, c(" ", " "))
  expect_identical(w$data$n, c(NA_real_, NA_real_))
  expect_identical(
    stats::setNames(as.list(w$meta@types), w$meta@names),
    list(b = "char", n = "num")
  )
  expect_identical(descriptor_value(w$meta, "lengths", "b"), 1L)
  b2 <- c(NA, TRUE)
  attr(b2, "sasonr.type") <- "num"
  expect_error(work_of(tibble::tibble(b = b2)), class = "sasonr_input_error")
})

test_that("T7: factor, list, complex and raw columns fail loud", {
  expect_error(
    work_of(data.frame(f = factor(c("a", "b")))),
    "as.character",
    class = "sasonr_input_error"
  )
  expect_error(work_of(tibble::tibble(l = list(1, 2))), class = "sasonr_input_error")
  expect_error(
    work_of(data.frame(z = complex(real = 1, imaginary = 1))),
    class = "sasonr_input_error"
  )
  expect_error(work_of(data.frame(r = as.raw(1:2))), class = "sasonr_input_error")
  expect_error(
    work_of(data.frame(t = as.difftime(1, units = "mins"))),
    class = "sasonr_input_error"
  )
})

test_that("T7: Date columns become SAS dates with DATE9.", {
  w <- work_of(data.frame(d = as.Date(c("1960-01-01", "2020-03-15", NA))))
  expect_identical(w$data$d, c(0, 21989, NA))
  expect_identical(descriptor_value(w$meta, "formats", "d"), sas_fmt("date9."))
  expect_null(attributes(w$data$d))
})

test_that("T7: a Date column keeps a format it carries", {
  d <- as.Date(c("2020-03-15"))
  attr(d, "format.sas") <- "YYMMDD10."
  w <- work_of(tibble::tibble(d = d))
  expect_identical(descriptor_value(w$meta, "formats", "d"), sas_fmt("yymmdd10."))
})

test_that("T7: a fractional Date that does not survive the shift fails loud", {
  expect_error(
    work_of(data.frame(d = structure(0.1, class = "Date"))),
    class = "sasonr_input_error"
  )
  expect_error(
    work_of(data.frame(d = structure(Inf, class = "Date"))),
    class = "sasonr_input_error"
  )
  w <- work_of(data.frame(d = structure(0.5, class = "Date")))
  expect_identical(w$data$d, 3653.5)
})

test_that("T7: UTC POSIXct columns become SAS datetimes with DATETIME19.", {
  x <- as.POSIXct(c("1960-01-01 00:00:00", "2020-03-15 12:30:05", NA), tz = "UTC")
  w <- work_of(data.frame(t = x))
  expect_identical(w$data$t, c(0, 1899894605, NA))
  expect_identical(descriptor_value(w$meta, "formats", "t"), sas_fmt("datetime19."))
})

test_that("T7: POSIXct columns in another time zone, or inexact, fail loud", {
  x <- as.POSIXct("2020-03-15 12:30:05", tz = "America/New_York")
  expect_error(work_of(data.frame(t = x)), "UTC", class = "sasonr_input_error")
  y <- as.POSIXct(0.1, origin = "1970-01-01", tz = "UTC")
  expect_error(work_of(data.frame(t = y)), class = "sasonr_input_error")
})

test_that("T7: hms columns become SAS times with TIME8.", {
  skip_if_not_installed("hms")
  w <- work_of(tibble::tibble(h = hms::hms(seconds = c(5, 3661, NA))))
  expect_identical(w$data$h, c(5, 3661, NA))
  expect_identical(descriptor_value(w$meta, "formats", "h"), sas_fmt("time8."))
})

test_that("T7: haven_labelled columns give their values, tagged NA as special missing", {
  skip_if_not_installed("haven")
  x <- haven::labelled(c(1, 2, haven::tagged_na("a")), c(one = 1), label = "L")
  w <- work_of(tibble::tibble(x = x, y = haven::labelled(c("a", "b", "c"), c(A = "a"))))
  expect_null(attributes(w$data$x))
  expect_identical(w$data$x[1:2], c(1, 2))
  expect_identical(sas_miss_code(w$data$x[3]), sas_miss_code(sas_na(".A")))
  expect_identical(w$data$y, c("a", "b", "c"))
  expect_identical(
    stats::setNames(as.list(w$meta@types), w$meta@names),
    list(x = "num", y = "char")
  )
})

test_that("T7: column names must be SAS names, unique when case is ignored", {
  expect_error(
    work_of(data.frame(Age = 1, age = 2)),
    "differ only by case",
    class = "sasonr_input_error"
  )
  expect_error(work_of(data.frame(`a b` = 1, check.names = FALSE)), class = "sasonr_input_error")
  expect_error(work_of(data.frame(`1x` = 1, check.names = FALSE)), class = "sasonr_input_error")
  expect_error(work_of(data.frame(x.1 = 1)), class = "sasonr_input_error")
  expect_error(
    work_of(stats::setNames(data.frame(1), strrep("a", 33L))),
    class = "sasonr_input_error"
  )
  w <- work_of(stats::setNames(data.frame(1), strrep("a", 32L)))
  expect_identical(names(w$data), strrep("a", 32L))
  w2 <- work_of(data.frame(Age = 1, `_b` = 2, check.names = FALSE))
  expect_identical(names(w2$data), c("age", "_b"))
  expect_identical(descriptor_value(w2$meta, "disp", "age"), "Age")
})

test_that("T7: haven's tagged NA in a plain double column is a special missing value", {
  skip_if_not_installed("haven")
  w <- work_of(data.frame(x = c(1, haven::tagged_na("a"), NA)))
  expect_identical(sas_miss_code(w$data$x), sas_miss_code(c(1, sas_na(".A"), NA)))
  # the same comparison with .A as from a haven_labelled column
  code <- "data b; set a; f = (x = .A); run;"
  tn <- haven::tagged_na("a")
  plain <- sas_run(code, work = list(a = data.frame(x = tn)))$work$b$f
  lab <- sas_run(code, work = list(a = tibble::tibble(x = haven::labelled(tn, c(lo = 1)))))$work$b$f
  expect_identical(plain, 1)
  expect_identical(lab, 1)
})

test_that("T7: members whose names differ only in case are refused", {
  expect_error(
    sas_run("data b; set a; run;", work = list(A = data.frame(x = 1), a = data.frame(x = 2))),
    "WORK.A is given twice",
    class = "sasonr_error"
  )
})
