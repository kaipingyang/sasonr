# Writing members through the XPORT engine (version 5 transport files) and
# non-ASCII text in .sas7bdat members.

skip_without_xpt_writer <- function() {
  testthat::skip_if_not(haven_writes_sas(), "haven cannot write formats")
}

# the log lines, a message wrapped at LINESIZE joined into one line
xport_notes <- function(r) {
  l <- as.character(sas_log(r, echo = FALSE))
  cont <- startsWith(l, "      ")
  grp <- cumsum(!cont)
  unname(vapply(split(l, grp), function(x) paste(trimws(x), collapse = " "), ""))
}

xport_lib <- function(f) paste0("libname xo xport '", f, "';\n")

test_that("a DATA step writes a transport file that a later step reads back", {
  skip_without_xpt_writer()
  f <- withr::local_tempfile(fileext = ".xpt")
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(paste0(
    xport_lib(f),
    "data xo.lower(label='Members');\n",
    "  length c $10;\n",
    "  format n 8.3;\n",
    "  label c = 'Char';\n",
    "  c = 'ab'; n = 1.5; Mixed = 2; output;\n",
    "  c = 'cd'; n = .A; Mixed = 3; output;\n",
    "run;\n",
    "libname xo clear;\n",
    "libname xi xport '",
    f,
    "';\n",
    "data back; set xi.lower; run;\n"
  ))
  m <- xpt_meta(f)$members
  expect_length(m, 1L)
  expect_identical(m[[1]]$name, "LOWER")
  expect_identical(m[[1]]$label, "Members")
  expect_identical(m[[1]]$vars$name, c("C", "N", "MIXED"))
  b <- r$work$back
  expect_identical(b$C, c("ab", "cd"))
  expect_identical(b$N[1], 1.5)
  expect_identical(sas_miss_code(b$N)[2], sas_miss_code(sas_missing(".A")))
  expect_true("NOTE: The data set XO.LOWER has 2 observations and 3 variables." %in% xport_notes(r))
})

test_that("long character variables and labels are truncated with their NOTEs", {
  skip_without_xpt_writer()
  f <- withr::local_tempfile(fileext = ".xpt")
  withr::local_options(sasonr.step_notes = TRUE)
  la <- strrep("a", 45)
  r <- sas_run(paste0(
    xport_lib(f),
    "data xo.sev(label='",
    strrep("D", 50),
    "');\n",
    "  length a $250 b 8;\n",
    "  a = repeat('a', 249); b = 1;\n",
    "  label a = '",
    la,
    "';\n",
    "run;\n",
    "data back; set xo.sev; n = lengthn(a); run;\n"
  ))
  m <- xport_notes(r)
  i <- match(
    c(
      paste0("NOTE: The variable label ", la, " has been truncated to ", strrep("a", 40), "."),
      "NOTE: The variable length for a has been truncated to 200 for the V6 engine.",
      "NOTE: The data set XO.SEV has 1 observations and 2 variables."
    ),
    m
  )
  expect_false(anyNA(i))
  expect_false(is.unsorted(i))
  mm <- xpt_meta(f)$members[[1]]
  expect_identical(mm$label, strrep("D", 40))
  expect_identical(as.integer(mm$vars$len[1]), 200L)
  expect_identical(r$work$back$n, 200)
})

test_that("numbers below the IBM range become the smallest IBM number", {
  skip_without_xpt_writer()
  f <- withr::local_tempfile(fileext = ".xpt")
  r <- sas_run(paste0(
    xport_lib(f),
    "data xo.rng; input v; datalines;\n1E-79\n-1E-300\n0\n7.3E75\n;\n",
    "data back; set xo.rng; run;\n"
  ))
  v <- r$work$back$V
  expect_identical(v[1:3], c(2^-260, -2^-260, 0))
  expect_identical(v[4], 2^252 * (1 - 2^-53))
})

test_that("each DATA step rewrites the transport file", {
  skip_without_xpt_writer()
  f <- withr::local_tempfile(fileext = ".xpt")
  r <- sas_run(paste0(
    xport_lib(f),
    "data xo.a; x = 1; run;\ndata xo.b; y = 2; run;\n",
    "data back; set xo.b; run;\n"
  ))
  m <- xpt_meta(f)$members
  expect_identical(vapply(m, `[[`, "", "name"), "B")
  expect_error(
    sas_run(paste0(xport_lib(f), "data back; set xo.a; run;\n")),
    class = "sasonr_unsupported"
  )
})

test_that("PROC COPY writes its members to one transport file in its order", {
  skip_without_xpt_writer()
  f <- withr::local_tempfile(fileext = ".xpt")
  sas_run(paste0(
    "data num; x = 1; run;\ndata chr; c = 'q'; run;\n",
    xport_lib(f),
    "proc copy in=work out=xo memtype=data; select num chr; run;\n"
  ))
  m <- xpt_meta(f)$members
  expect_identical(vapply(m, `[[`, "", "name"), c("NUM", "CHR"))
})

test_that("what the XPORT engine rejects or what is not modelled fails loud", {
  skip_without_xpt_writer()
  f <- withr::local_tempfile(fileext = ".xpt")
  lib <- xport_lib(f)
  bad <- c(
    "data xo.lname; a_long_name = 1; run;",
    "data xo.long_member; x = 1; run;",
    "proc format; value longfmtname 1 = 'one'; run; data xo.f; x = 1; format x longfmtname.; run;",
    "data xo.n; x = 1E75; run;",
    "data xo.s; length x 4; x = 1; run;",
    "data xo.a xo.b; x = 1; run;",
    "data w; x = 1; run; proc sql; create table xo.t as select * from w; quit;",
    "data w; length c $300; c = 'x'; run; proc copy in=work out=xo; select w; run;"
  )
  for (code in bad) {
    expect_error(sas_run(paste0(lib, code)), class = "sasonr_unsupported", label = code)
  }
})

test_that("a .sas7bdat member keeps non-ASCII names, labels and values", {
  skip_without_xpt_writer()
  d <- withr::local_tempdir()
  r <- sas_run(paste0(
    "libname out '",
    d,
    "';\n",
    "data out.cn; length c $12; c = '\u4e2d\u6587'; label c = '\u6807\u7b7e'; run;\n",
    "data back; set out.cn; run;\n"
  ))
  h <- haven::read_sas(file.path(d, "cn.sas7bdat"))
  expect_identical(as.vector(h$c), "\u4e2d\u6587")
  expect_identical(attr(h$c, "label"), "\u6807\u7b7e")
  expect_identical(sub(" +$", "", r$work$back$c), "\u4e2d\u6587")
})

test_that("date and datetime variables keep their stored numbers", {
  skip_without_xpt_writer()
  f <- withr::local_tempfile(fileext = ".xpt")
  r <- sas_run(paste0(
    xport_lib(f),
    "data xo.dt; d = 0; t = 1.5; format d date9. t datetime20.; run;\n",
    "data back; set xo.dt; run;\n"
  ))
  expect_identical(r$work$back$D, 0)
  expect_identical(r$work$back$T, 1.5)
})
