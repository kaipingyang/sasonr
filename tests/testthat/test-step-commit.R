# The write set of a step (step_commit.R): runs the engine discards leave no
# effect, the run it keeps writes its files once, a step that ends with an
# unhandled condition leaves the session as it was.

test_that("a vectorised attempt and its re-run write a FILE MOD file once", {
  path <- withr::local_tempfile(fileext = ".txt")
  code <- sprintf('data _null_; set a; y=1/x; file "%s" mod; put y; run;', path)
  for (level in c("auto", "L3")) {
    unlink(path)
    res <- sas_run(code, work = list(a = data.frame(x = c(1, 0))), level = level)
    expect_identical(res$status, "ok")
    expect_identical(readLines(path), c("1", "."))
  }
})

test_that("the row search does not run a step with a FILE statement", {
  path <- withr::local_tempfile(fileext = ".txt")
  withr::local_options(sasonr.rerun_rows_min = 2L)
  x <- c(1, 2, 0, 4, 5, 6, 7, 8)
  code <- sprintf('data b; set a; y=1/x; file "%s"; put y; run;', path)
  res <- sas_run(code, work = list(a = data.frame(x = x)))
  expect_identical(
    readLines(path),
    c("1", "0.5", ".", "0.25", "0.2", "0.1666666667", "0.1428571429", "0.125")
  )
  expect_identical(res$work$b$y, c(1, 0.5, NA, 0.25, 0.2, 1 / 6, 1 / 7, 0.125))
})

test_that("checking or translating a program writes no ODS file", {
  for (fmt in c("html", "rtf")) {
    new <- withr::local_tempfile(fileext = paste0(".", fmt))
    old <- withr::local_tempfile(fileext = paste0(".", fmt))
    writeLines("keep me", old)
    before <- readBin(old, "raw", file.size(old))
    progs <- c(
      sprintf('ods %s file="%s"; ods %s close;', fmt, new, fmt),
      sprintf('ods %s file="%s"; ods _all_ close;', fmt, old)
    )
    for (f in list(sas_check, sas_translate)) {
      for (p in progs) {
        f(p)
      }
      expect_false(file.exists(new))
      expect_identical(readBin(old, "raw", file.size(old)), before)
    }
  }
  # running the program writes the file
  new <- withr::local_tempfile(fileext = ".html")
  sas_run(sprintf('ods html file="%s"; ods html close;', new))
  expect_true(file.exists(new))
})

test_that("a re-run in place reads the metadata of the step's input", {
  code <- "data a(keep=y); set a(keep=x); y=1/x; run;"
  for (level in c("auto", "L3")) {
    res <- sas_run(
      code,
      work = list(a = data.frame(x = c(1, 0))),
      level = level,
      on_error = "abort"
    )
    expect_identical(res$work$a$y, c(1, NA))
  }
})

test_that("a step that ends with an unhandled condition leaves the session as it was", {
  fail_at_end <- function(code, ...) {
    with_mocked_bindings(
      sas_run(code, ...),
      step_finish = function(...) abort_unsupported("a probe of the step's end")
    )
  }
  for (on_error in c("abort", "sas")) {
    s <- sas_session(work = list(a = data.frame(x = c(1, 0))))
    sas_run("data c; z = 1; run;", session = s)
    meta <- s$meta
    expect_error(
      fail_at_end("data a(keep=y); set a(keep=x); y=1/x; run;", session = s, on_error = on_error),
      "probe of the step's end"
    )
    expect_identical(names(s$work$a), "x")
    expect_identical(s$meta, meta)
    expect_identical(s$last, "c")
    expect_error(
      fail_at_end("data b; set a(keep=x); run;", session = s, on_error = on_error),
      "probe of the step's end"
    )
    expect_false(exists("b", envir = s$work, inherits = FALSE))
    expect_null(s$meta$b)
    expect_identical(s$last, "c")
  }
})

test_that("FILE PRINT output comes from the run the engine keeps", {
  code <- "title; data _null_; set a; y=1/x; file print; put y; run;"
  lst <- lapply(c("auto", "L3"), function(level) {
    r <- sas_run(code, work = list(a = data.frame(x = c(1, 0))), level = level)
    as.character(r$listing)
  })
  expect_identical(lst[[1]], c("1", "."))
  expect_identical(lst[[2]], lst[[1]])
})

test_that("a rolled-back step leaves no DuckDB registration of its outputs", {
  s <- sas_session(work = list(a = data.frame(x = c(1, 0))))
  sas_run("proc sql; create table b as select x from a; quit;", session = s)
  fail_at_end <- function(code) {
    with_mocked_bindings(
      sas_run(code, session = s, on_error = "abort"),
      step_finish = function(eng, ...) {
        # the step's own registration of the member it replaced
        eng$s <- eng$session
        sql_duck_reg_entry(eng, "a", "y")
        abort_unsupported("a probe of the step's end")
      }
    )
  }
  expect_error(fail_at_end("data a(keep=y); set a; y=1/x; run;"), "probe")
  e <- s$sql$reg[["a"]]
  expect_true(is.null(e) || identical(e$addr, rlang::obj_address(s$work$a)))
  r <- sas_run("proc sql; create table c as select x from a; quit;", session = s)
  expect_identical(r$work$c$x, c(1, 0))
})
