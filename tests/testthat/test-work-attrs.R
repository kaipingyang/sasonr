# Column attributes of R data frames added to WORK (session_add_work()):
# the stamp rules (T5), replacing a member (T6), the data-level functions
# (T11) and the display-case names of sas_work().

stamped <- function(x, var, fmt = NULL, label = NULL, len = NULL) {
  col_attrs_set(
    x,
    list(label = label, format = if (!is.null(fmt)) sas_fmt(fmt), length = len, var = var)
  )
}

add_meta <- function(df, ...) {
  s <- sas_session(work = list(d = df), ...)
  on.exit(sas_session_close(s))
  list(meta = sas_meta(s)$d, data = get("d", envir = s$work))
}

test_that("T5 A: attributes stamped for the column's own variable are taken", {
  df <- tibble::tibble(Age = stamped(c(1, 2), "age", fmt = "5.1", label = "Age (y)", len = 8L))
  w <- add_meta(df)
  expect_identical(descriptor_value(w$meta, "formats", "age"), sas_fmt("5.1"))
  expect_identical(descriptor_value(w$meta, "labels", "age"), "Age (y)")
  expect_identical(descriptor_value(w$meta, "disp", "age"), "Age")
  expect_null(attributes(w$data$age))
})

test_that("T5 B: unstamped attributes (as haven::read_sas() gives them) are taken", {
  x <- c(1, 2)
  attr(x, "label") <- "Dose"
  attr(x, "format.sas") <- "8.2"
  c1 <- c("a", "bb")
  attr(c1, "format.sas") <- "$CHAR5."
  attr(c1, "sasonr.length") <- 5L
  w <- add_meta(tibble::tibble(x = x, c1 = c1))
  expect_identical(descriptor_value(w$meta, "formats", "x"), sas_fmt("8.2"))
  expect_identical(descriptor_value(w$meta, "labels", "x"), "Dose")
  expect_identical(descriptor_value(w$meta, "formats", "c1"), sas_fmt("$char5."))
  expect_identical(descriptor_value(w$meta, "lengths", "c1"), 5L)
  expect_identical(w$data$c1, c("a    ", "bb   "))
  expect_null(attributes(w$data$x))
})

test_that("T5 C1: a copy of a variable still present loses the copied attributes", {
  x <- stamped(c(1, 2), "x", fmt = "5.1", label = "X")
  df <- dplyr::mutate(tibble::tibble(x = x), y = x * 2)
  expect_identical(attr(df$y, "sasonr.var"), "x")
  w <- add_meta(df)
  expect_identical(descriptor_value(w$meta, "formats", "x"), sas_fmt("5.1"))
  expect_null(descriptor_value(w$meta, "formats", "y"))
  expect_null(descriptor_value(w$meta, "labels", "y"))
  expect_identical(descriptor_value(w$meta, "lengths", "y"), 8L)
})

test_that("T5 C2: the only column claiming a variable that is gone is a rename", {
  df <- tibble::tibble(x = stamped(c("a", "b"), "x", fmt = "$3.", label = "X", len = 3L))
  df <- dplyr::rename(df, y = x)
  expect_message(w <- add_meta(df), "rename", class = "sasonr_attr_rename")
  expect_identical(descriptor_value(w$meta, "formats", "y"), sas_fmt("$3."))
  expect_identical(descriptor_value(w$meta, "labels", "y"), "X")
  expect_identical(descriptor_value(w$meta, "lengths", "y"), 3L)
})

test_that("T5 C3: several columns claiming a variable that is gone fail loud", {
  x <- stamped(c(1, 2), "x", fmt = "5.1")
  df <- dplyr::transmute(tibble::tibble(x = x), y = x, z = x * 2)
  expect_error(add_meta(df), "carry the attributes of X", class = "sasonr_attr_inherited")
})

test_that("T5 D: bare columns take the defaults", {
  w <- add_meta(tibble::tibble(c1 = c("ab", NA), n = c(1, 2)))
  expect_identical(stats::setNames(as.list(w$meta@lengths), w$meta@names), list(c1 = 2L, n = 8L))
  expect_true(all(vapply(w$meta@formats, is.null, NA)))
  expect_true(all(vapply(w$meta@labels, is.null, NA)))
})

test_that("declared lengths are checked against the values", {
  long <- c("abc")
  attr(long, "sasonr.length") <- 2L
  expect_error(
    add_meta(tibble::tibble(c1 = long)),
    "longer than its length",
    class = "sasonr_input_error"
  )
  n <- 1 / 3
  attr(n, "sasonr.length") <- 4L
  expect_error(
    add_meta(tibble::tibble(n = n)),
    "cannot store exactly",
    class = "sasonr_input_error"
  )
  ok <- sas_num_store(1 / 3, 4L)
  attr(ok, "sasonr.length") <- 4L
  expect_identical(descriptor_value(add_meta(tibble::tibble(n = ok))$meta, "lengths", "n"), 4L)
})

test_that("the data set label is read; sort information on a data frame fails loud", {
  df <- data.frame(x = 1)
  attr(df, "label") <- "Subjects"
  expect_identical(add_meta(df)$meta@memlabel, "Subjects")
  attr(df, "sasonr.sortedby") <- list(vars = "x", descending = FALSE)
  expect_error(add_meta(df), class = "sasonr_unsupported")
})

test_that("T6: replacing a member whose variables had attributes (attrs =)", {
  s <- sas_session()
  on.exit(sas_session_close(s))
  sas_run("data a; length c $8; c = 'x'; n = 1; format n 5.1; label c = 'Code'; run;", session = s)
  bare <- data.frame(c = "y", n = 2)
  expect_error(sas_work_add(s, list(a = bare)), "C, N", class = "sasonr_attr_lost")
  expect_identical(descriptor_value(sas_meta(s)$a, "formats", "n"), sas_fmt("5.1"))
  sas_work_add(s, list(a = bare), attrs = "keep")
  expect_identical(descriptor_value(sas_meta(s)$a, "formats", "n"), sas_fmt("5.1"))
  expect_identical(descriptor_value(sas_meta(s)$a, "labels", "c"), "Code")
  expect_identical(descriptor_value(sas_meta(s)$a, "lengths", "c"), 8L)
  expect_identical(get("a", envir = s$work)$c, "y       ")
  sas_work_add(s, list(a = bare), attrs = "columns")
  expect_null(descriptor_value(sas_meta(s)$a, "formats", "n"))
  expect_identical(descriptor_value(sas_meta(s)$a, "lengths", "c"), 1L)
  # columns with attributes win over the old metadata
  n2 <- 3
  attr(n2, "format.sas") <- "8.3"
  sas_run("data a; n = 1; format n 5.1; run;", session = s)
  sas_work_add(s, list(a = data.frame(n = n2)))
  expect_identical(descriptor_value(sas_meta(s)$a, "formats", "n"), sas_fmt("8.3"))
  # "keep" needs the same type
  sas_run("data a; n = 1; format n 5.1; run;", session = s)
  expect_error(
    sas_work_add(s, list(a = data.frame(n = "x")), attrs = "keep"),
    class = "sasonr_attr_lost"
  )
})

test_that("T6: a new member, or variables with default metadata, never conflict", {
  s <- sas_session(work = list(a = data.frame(c = "xyz", n = 1)))
  on.exit(sas_session_close(s))
  sas_work_add(s, list(a = data.frame(c = "x", n = 2)))
  expect_identical(descriptor_value(sas_meta(s)$a, "lengths", "c"), 1L)
  sas_work_add(s, list(b = data.frame(n = 1)))
  expect_true("b" %in% names(sas_work(s)))
})

test_that("a plain format attribute (fmtr) is ignored with a message; the label is read", {
  x <- c(1.234, 5.6)
  attr(x, "label") <- "Dose"
  attr(x, "format") <- "%.1f"
  f <- function(v) sprintf("%.2f", v)
  y <- c(2, 3)
  attr(y, "format") <- f
  z <- c("a", "b")
  attr(z, "format") <- structure(list(), class = "fmt")
  expect_message(
    w <- add_meta(tibble::tibble(x = x, y = y, z = z, n = 1)),
    "Columns x, y, z of `d` carry a `format` attribute \\(as fmtr writes\\), which is not read",
    class = "sasonr_attr_foreign"
  )
  expect_identical(
    Filter(Negate(is.null), stats::setNames(w$meta@labels, w$meta@names)),
    list(x = "Dose")
  )
  expect_true(all(vapply(w$meta@formats, is.null, NA)))
  expect_identical(w$data$x, c(1.234, 5.6))
  expect_null(attributes(w$data$x))
  # a SAS format in format.sas is read as before; the plain attribute next to it is not
  v <- 3
  attr(v, "format.sas") <- "8.3"
  attr(v, "format") <- "%5.1f"
  expect_message(
    w <- add_meta(tibble::tibble(v = v)),
    "Column v of `d` carries",
    class = "sasonr_message"
  )
  expect_identical(descriptor_value(w$meta, "formats", "v"), sas_fmt("8.3"))
  # no message without the attribute
  expect_no_message(add_meta(tibble::tibble(n = 1)))
})

test_that("a plain format attribute makes a bare column under every attrs = mode", {
  s <- sas_session()
  on.exit(sas_session_close(s))
  sas_run("data a; n = 1; format n 5.1; run;", session = s)
  n <- 2
  attr(n, "format") <- "%.1f"
  expect_error(
    expect_message(sas_work_add(s, list(a = data.frame(n = n))), class = "sasonr_attr_foreign"),
    class = "sasonr_attr_lost"
  )
  expect_message(
    sas_work_add(s, list(a = data.frame(n = n)), attrs = "keep"),
    class = "sasonr_attr_foreign"
  )
  expect_identical(descriptor_value(sas_meta(s)$a, "formats", "n"), sas_fmt("5.1"))
  expect_message(
    sas_work_add(s, list(a = data.frame(n = n)), attrs = "columns"),
    class = "sasonr_attr_foreign"
  )
  expect_null(descriptor_value(sas_meta(s)$a, "formats", "n"))
})

test_that("T11: sas_proc_means() groups CLASS values by the format a column carries", {
  g <- c(1.2, 1.4, 2.6)
  df <- data.frame(g = g, y = c(1, 2, 4))
  ref <- sas_run("proc means data=d n mean; class g; format g 1.; var y; run;", work = list(d = df))
  attr(df$g, "format.sas") <- "1."
  m <- sas_proc_means(df, var = "y", class = "g", stats = c("n", "mean"))$tables[[1]]
  expect_identical(as.data.frame(m), as.data.frame(ref$ods@tables[[1]]))
  expect_identical(nrow(as.data.frame(m)), 2L)
})

test_that("sas_work() gives the column names in display case", {
  s <- sas_session(work = list(dm = data.frame(USUBJID = "S01", Age = 34)))
  on.exit(sas_session_close(s))
  sas_run("data b; set dm; AgeGrp = 'A'; run;", session = s)
  expect_identical(names(sas_work(s)$dm), c("USUBJID", "Age"))
  expect_identical(names(sas_work(s)$b), c("USUBJID", "Age", "AgeGrp"))
  expect_identical(names(get("b", envir = s$work)), c("usubjid", "age", "agegrp"))
})

test_that("metadata fallbacks are internal errors (export, DICTIONARY, empty data sets)", {
  res <- sas_run("data a; x = 1; c = 'y'; run;")
  bad <- res
  bad$meta$a <- NULL
  expect_error(sas_export_work(bad, tempfile()), class = "sasonr_internal_error")
  bad <- res
  bad$meta$a <- list(vars = "x")
  expect_error(sas_export_work(bad, tempfile(), values = FALSE), class = "sasonr_internal_error")
  s <- sas_session(work = list(a = data.frame(x = 1)))
  on.exit(sas_session_close(s))
  s$meta$a <- list(
    vars = "x",
    type = list(x = "num"),
    len = list(),
    formats = list(),
    disp = list(x = "x")
  )
  expect_error(
    sas_run(
      "proc sql; create table d as select * from dictionary.columns where libname = 'WORK'; quit;",
      session = s,
      on_error = "abort"
    ),
    class = "sasonr_internal_error"
  )
})
