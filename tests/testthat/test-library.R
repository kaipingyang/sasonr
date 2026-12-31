# Permanent libraries (LIBNAME): XPORT transport files and V9 directories of
# .sas7bdat members.

# A transport file written by haven (version 5): member MEMBER, x = 1:3,
# s = "a", "b", "c" (a character variable of length 4).
xpt_file <- function() {
  if (!requireNamespace("haven", quietly = TRUE)) {
    testthat::skip("haven is not installed")
  }
  f <- withr::local_tempfile(fileext = ".xpt", .local_envir = parent.frame())
  d <- data.frame(x = c(1, 2, 3), s = c("a", "b", "c"))
  attr(d$s, "width") <- 4L
  haven::write_xpt(d, f, version = 5, name = "MEMBER")
  f
}

skip_without_writer <- function() {
  testthat::skip_if_not(haven_writes_sas(), "haven cannot write formats to .sas7bdat files")
}

notes_of <- function(r) as.character(sas_log(r, echo = FALSE))

test_that("LIBNAME XPORT reads a member with its attributes; CLEAR deassigns", {
  f <- xpt_file()
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(paste0(
    "libname xi xport '",
    f,
    "';\ndata back; set xi.member; run;\nlibname xi clear;"
  ))
  expect_identical(nrow(r$work$back), 3L)
  m <- notes_of(r)
  expect_true("NOTE: Libref XI was successfully assigned as follows:" %in% m)
  expect_true("NOTE: There were 3 observations read from the data set XI.MEMBER." %in% m)
  expect_true("NOTE: Libref XI has been deassigned." %in% m)
})

test_that("unknown engines, missing transport paths and long librefs fail loud", {
  expect_error(sas_run("libname x xport 'nosuchdir_zz/a.xpt'; run;"), class = "sasonr_unsupported")
  expect_error(sas_run("libname x json 'a.json';"), class = "sasonr_unsupported")
  expect_error(sas_run("libname trialdata 'x';"), class = "sasonr_unsupported")
})

test_that("a library assigned with ACCESS=READONLY is not written", {
  d <- withr::local_tempdir()
  expect_error(
    sas_run(paste0("libname ro '", d, "' access=readonly; data ro.new; x = 1; run;")),
    class = "sasonr_unsupported"
  )
  expect_length(list.files(d), 0L)
})

test_that("a DATA step writes a member that later steps and sessions read back", {
  skip_without_writer()
  d <- withr::local_tempdir()
  withr::local_options(sasonr.step_notes = TRUE)
  code <- paste0(
    "libname out '",
    d,
    "';\n",
    "data out.attrs;\n",
    "  length c $12;\n",
    "  format n 8.2 dt date9.;\n",
    "  informat dt date9.;\n",
    "  label c = 'Char label' n = 'Num label';\n",
    "  input c $ n dt : date9.;\n",
    "  datalines;\n",
    "abc 1.25 15MAR2021\n",
    "xyz . 01JAN1960\n",
    ";\n",
    "data back; set out.attrs; run;\n"
  )
  r <- sas_run(code)
  expect_true(file.exists(file.path(d, "attrs.sas7bdat")))
  # the library member is not a WORK member
  expect_identical(names(r$work), "back")
  m <- notes_of(r)
  expect_true("NOTE: The data set OUT.ATTRS has 2 observations and 3 variables." %in% m)
  expect_true("NOTE: There were 2 observations read from the data set OUT.ATTRS." %in% m)
  # a new session reads the file
  r2 <- sas_run(paste0("libname in '", d, "';\ndata again; set in.attrs; run;"))
  back <- r2$work$again
  expect_identical(back$c, c("abc", "xyz"))
  expect_identical(back$n, c(1.25, NA))
  expect_identical(back$dt, c(22354, 0))
})

test_that("a DATA step reading and writing library members is written in the declared-input form", {
  skip_without_writer()
  d <- withr::local_tempdir()
  prog <- paste0(
    "libname out '",
    d,
    "';\n",
    "data base; input id x; datalines;\n1 2\n2 3\n;\n",
    "data out.want; set base; y = x + 1; run;\n",
    "data back; set out.want; run;"
  )
  r <- sas_run(prog)
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_match(txt, 'data = "out.want",\n    set = "base",', fixed = TRUE)
  expect_match(txt, 'data = "back",\n    set = "out.want",', fixed = TRUE)
  expect_false(grepl("sas_rt_ds", txt, fixed = TRUE))
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt, keep.source = FALSE), env))
  s <- env$s
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
  expect_true(file.exists(file.path(d, "want.sas7bdat")))
})

test_that("a library input keeps its formats through a declared form with output KEEP=", {
  skip_without_writer()
  d <- withr::local_tempdir()
  sas_run(paste0(
    "libname src '",
    d,
    "';\n",
    "data src.base; x = 0; format x datetime20.; y = 1; run;"
  ))
  r <- sas_run(paste0(
    "libname src '",
    d,
    "' access=readonly;\n",
    "data out; set src.base(keep=x y); keep x; run;"
  ))
  expect_identical(names(r$work$out), "x")
  expect_identical(toupper(descriptor_value(r$meta$out, "formats", "x")$text), "DATETIME20.")
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_match(txt, 'sas_dataset("src.base", keep = c("x", "y"))', fixed = TRUE)
  expect_false(grepl("sas_rt_ds", txt, fixed = TRUE))
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt, keep.source = FALSE), env))
  s <- env$s
  expect_identical(sas_work(s), r$work)
  expect_identical(unclass(sas_log(s)), unclass(sas_log(r)))
  expect_identical(toupper(descriptor_value(sas_meta(s)$out, "formats", "x")$text), "DATETIME20.")
})

test_that("the attributes of a written member survive a new session", {
  skip_without_writer()
  d <- withr::local_tempdir()
  sas_run(paste0(
    "libname out '",
    d,
    "';\n",
    "data out.m; length c $12; format n 8.2 dt date9.; informat dt date9.;",
    " label c = 'Char label'; c = 'a'; n = 1; dt = 0; x = .a; y = ._; run;"
  ))
  s <- sas_session()
  sas_run(paste0("libname in '", d, "';\ndata again; set in.m; run;"), session = s)
  m <- sas_meta(s)$again
  expect_identical(descriptor_value(m, "lengths", "c"), 12L)
  expect_identical(toupper(descriptor_value(m, "formats", "n")$text), "8.2")
  expect_identical(toupper(descriptor_value(m, "formats", "dt")$text), "DATE9.")
  expect_identical(toupper(descriptor_value(m, "informats", "dt")$text), "DATE9.")
  expect_identical(descriptor_value(m, "labels", "c"), "Char label")
  v <- sas_work(s)$again
  expect_identical(sas_miss_code(v$x), 2L)
  expect_identical(sas_miss_code(v$y), 0L)
})

test_that("PROC SQL reads and creates members of a permanent library", {
  skip_without_writer()
  d <- withr::local_tempdir()
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(paste0(
    "libname out '",
    d,
    "';\n",
    "data base; input g $ x; datalines;\na 1\na 2\nb 3\n;\n",
    "proc sql;\n",
    "  create table out.sq as select g, x as sx from base where x > 1;\n",
    "  create table q as select sq.g, sx from out.sq where sx > 2;\n",
    "quit;\n"
  ))
  expect_true(file.exists(file.path(d, "sq.sas7bdat")))
  expect_identical(r$work$q$sx, 3)
  expect_true("NOTE: Table OUT.SQ created, with 2 rows and 2 columns." %in% notes_of(r))
})

test_that("PROC COPY copies members between WORK and a library", {
  skip_without_writer()
  d <- withr::local_tempdir()
  withr::local_options(sasonr.step_notes = TRUE)
  r <- sas_run(paste0(
    "libname out '",
    d,
    "';\n",
    "data one; a = 1; run;\n",
    "data two; z = 5; run;\n",
    "proc copy in=work out=out; select two one; run;\n",
    "proc datasets library=work kill nolist; run; quit;\n",
    "proc copy in=out out=work; run;\n"
  ))
  expect_setequal(list.files(d), c("one.sas7bdat", "two.sas7bdat"))
  expect_setequal(names(r$work), c("one", "two"))
  m <- notes_of(r)
  at <- match(
    c(
      "NOTE: Copying WORK.TWO to OUT.TWO (memtype=DATA).",
      "NOTE: Copying WORK.ONE to OUT.ONE (memtype=DATA).",
      "NOTE: Copying OUT.ONE to WORK.ONE (memtype=DATA).",
      "NOTE: Copying OUT.TWO to WORK.TWO (memtype=DATA)."
    ),
    m
  )
  expect_false(anyNA(at))
  expect_false(is.unsorted(at))
})

test_that("sas_proc_copy() runs PROC COPY and the script shows the verb", {
  skip_without_writer()
  d <- withr::local_tempdir()
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_libname(s, "out", d)
  sas_deferred(s, sas_src(1L, "data one; a = 1; run;"))
  sas_proc_step(s, sas_proc_copy("work", "out", select = "one"))
  expect_true(file.exists(file.path(d, "one.sas7bdat")))
  prog <- paste0(
    "libname out '",
    d,
    "';\n",
    "data one; a = 1; run;\n",
    "proc copy in=work out=out; select one; run;\n"
  )
  txt <- paste(as.character(sas_script(sas_translate(prog))), collapse = "\n")
  expect_match(txt, "sas_proc_copy(", fixed = TRUE)
  expect_match(txt, "sas_proc_step(", fixed = TRUE)
  expect_match(txt, "inlib = \"work\"", fixed = TRUE)
  expect_match(txt, "outlib = \"out\"", fixed = TRUE)
  r <- sas_run(prog)
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = as.character(sas_script(sas_translate(prog)))), env))
  expect_identical(sas_work(env$s), r$work)
  expect_identical(as.character(sas_log(env$s)), as.character(sas_log(r)))
})

test_that("attributes a .sas7bdat file cannot hold fail loud when written", {
  skip_without_writer()
  d <- withr::local_tempdir()
  lib <- paste0("libname out '", d, "';\n")
  expect_error(
    sas_run(paste0(lib, "data out.a(label='A label'); x = 1; run;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste0(lib, "data out.b; length x 4; x = 1; run;")),
    class = "sasonr_unsupported"
  )
})

test_that("members of a library read from files fail loud where they need what is not read", {
  skip_without_writer()
  d <- withr::local_tempdir()
  sas_run(paste0("libname out '", d, "';\ndata out.a; x = 1; run;"))
  lib <- paste0("libname in '", d, "';\n")
  # a member that is not there: the ERROR of a data set that does not exist
  expect_error(
    sas_run(paste0(lib, "data b; set in.nosuch; run;")),
    "File IN.NOSUCH.DATA does not exist.",
    fixed = TRUE
  )
  # PROC CONTENTS (sort information, host fields)
  expect_error(sas_run(paste0(lib, "proc contents data=in.a; run;")), class = "sasonr_unsupported")
  # PROC DELETE and PROC DATASETS of a library member
  expect_error(sas_run(paste0(lib, "proc delete data=in.a; run;")), class = "sasonr_unsupported")
  expect_true(file.exists(file.path(d, "a.sas7bdat")))
  # an index next to the member
  file.create(file.path(d, "a.sas7bndx"))
  expect_error(sas_run(paste0(lib, "data b; set in.a; run;")), class = "sasonr_unsupported")
})

test_that("the store re-reads a member whose file changed", {
  skip_without_writer()
  d <- withr::local_tempdir()
  s <- sas_session()
  sas_run(paste0("libname out '", d, "';\ndata out.a; x = 1; run;"), session = s)
  sas_run(paste0("libname o2 '", d, "';\ndata o2.a; x = 2; run;"))
  sas_run("data b; set out.a; run;", session = s)
  expect_identical(sas_work(s)$b$x, 2)
})

test_that("SQL queries keep library member names as qualifiers", {
  skip_without_writer()
  d <- withr::local_tempdir()
  r <- sas_run(paste0(
    "libname out '",
    d,
    "';\ndata out.t; x = 1; run;\n",
    "proc sql; create table q as select t.x from out.t; quit;"
  ))
  expect_identical(r$work$q$x, 1)
})

test_that("reading a library member through PROCs", {
  skip_without_writer()
  d <- withr::local_tempdir()
  r <- sas_run(paste0(
    "libname out '",
    d,
    "';\ndata out.t; input x; datalines;\n3\n1\n2\n;\n",
    "proc sort data=out.t out=s; by x; run;\n",
    "proc means data=out.t noprint; var x; output out=m sum=sx; run;\n"
  ))
  expect_identical(r$work$s$x, c(1, 2, 3))
  expect_identical(r$work$m$sx, 6)
})

test_that("an existing file that is not a SAS data set is not replaced", {
  skip_without_writer()
  d <- withr::local_tempdir()
  writeLines("not a data set", file.path(d, "a.sas7bdat"))
  expect_error(
    sas_run(paste0("libname out '", d, "';\ndata out.a; x = 1; run;")),
    class = "sasonr_unsupported"
  )
  expect_identical(readLines(file.path(d, "a.sas7bdat")), "not a data set")
})

test_that("a step ended by an exception keeps an existing member", {
  skip_without_writer()
  withr::local_options(sasonr.on_error = "sas")
  d <- withr::local_tempdir()
  r <- sas_run(paste0(
    "options nosyntaxcheck;\n",
    "libname o '",
    d,
    "';\n",
    "data o.e3; x = 1; output; output; run;\n",
    "data o.e3; r = constant('EXACTINT', 1e300); run;\n",
    "data e2; set o.e3; run;\n"
  ))
  expect_identical(names(r$work$e2), "x")
  expect_identical(r$work$e2$x, c(1, 1))
  back <- haven::read_sas(file.path(d, "e3.sas7bdat"))
  expect_identical(names(back), "x")
})

test_that("a step ended by an exception writes a new member with 0 observations", {
  skip_without_writer()
  withr::local_options(sasonr.on_error = "sas")
  d <- withr::local_tempdir()
  r <- sas_run(paste0(
    "options nosyntaxcheck;\n",
    "libname o '",
    d,
    "';\n",
    "data o.n1; x = 1; r = constant('EXACTINT', 1e300); run;\n",
    "data rn; set o.n1; run;\n"
  ))
  expect_identical(nrow(r$work$rn), 0L)
  expect_identical(names(r$work$rn), c("x", "r"))
})

test_that("sort information, index files and catalogs fail loud where they are not modelled", {
  skip_without_writer()
  d <- withr::local_tempdir()
  lib <- paste0("libname o '", d, "';\n")
  # a sorted output data set: the file would lose its sort information
  expect_error(
    sas_run(paste0(
      lib,
      "data a; x = 2; output; x = 1; output; run;\nproc sort data=a out=o.s; by x; run;"
    )),
    class = "sasonr_unsupported"
  )
  # an index file next to the member written
  file.create(file.path(d, "ix.sas7bndx"))
  expect_error(sas_run(paste0(lib, "data o.ix; x = 1; run;")), class = "sasonr_unsupported")
  # PROC COPY without MEMTYPE=DATA while WORK holds a format catalog
  expect_error(
    sas_run(paste0(
      lib,
      "proc format; value yn 1 = 'Yes'; run;\ndata one; x = 1; run;\n",
      "proc copy in=work out=o; select one; run;"
    )),
    class = "sasonr_unsupported"
  )
  r <- sas_run(paste0(
    lib,
    "proc format; value yn 1 = 'Yes'; run;\ndata one; x = 1; run;\n",
    "proc copy in=work out=o memtype=data; select one; run;"
  ))
  expect_true(file.exists(file.path(d, "one.sas7bdat")))
})

test_that("a member written by the session reads back as not sorted", {
  skip_without_writer()
  d <- withr::local_tempdir()
  sas_run(paste0("libname o '", d, "';\ndata o.t; input x; datalines;\n2\n1\n;\n"))
  r <- sas_run(paste0("libname i '", d, "';\nproc sort data=i.t out=s; by x; run;"))
  expect_identical(r$work$s$x, c(1, 2))
})

test_that("an exception keeps a member the session has not read", {
  skip_without_writer()
  withr::local_options(sasonr.on_error = "sas")
  d <- withr::local_tempdir()
  sas_run(paste0("libname o '", d, "';\ndata o.e3; x = 1; output; output; run;"))
  stop_step <- "data o.e3; r = constant('EXACTINT', 1e300); run;\n"
  # a new run
  r <- sas_run(paste0(
    "options nosyntaxcheck;\nlibname o '",
    d,
    "';\n",
    stop_step,
    "data e2; set o.e3; run;\n"
  ))
  expect_identical(r$work$e2$x, c(1, 1))
  expect_true(
    "WARNING: Data set O.E3 was not replaced because this step was stopped." %in% notes_of(r)
  )
  # the libref cleared and assigned again in one run
  r <- sas_run(paste0(
    "options nosyntaxcheck;\nlibname o '",
    d,
    "';\ndata z; set o.e3; run;\nlibname o clear;\nlibname o '",
    d,
    "';\n",
    stop_step,
    "data e2; set o.e3; run;\n"
  ))
  expect_identical(r$work$e2$x, c(1, 1))
  expect_identical(nrow(haven::read_sas(file.path(d, "e3.sas7bdat"))), 2L)
})

test_that("a step stopped by an execution-time ERROR keeps existing data sets", {
  skip_without_writer()
  withr::local_options(sasonr.on_error = "sas", sasonr.step_notes = TRUE)
  d <- withr::local_tempdir()
  r <- sas_run(paste0(
    "options nosyntaxcheck;\nlibname o '",
    d,
    "';\n",
    "data c; x = 1; z = 5; run;\n",
    "data o.c; x = 1; z = 5; run;\n",
    "data c; length y $8; y = symget(' '); run;\n",
    "data o.c; length y $8; y = symget(' '); run;\n",
    "data rw; set c; run;\ndata rc; set o.c; run;\n"
  ))
  expect_identical(names(r$work$rw), c("x", "z"))
  expect_identical(names(r$work$rc), c("x", "z"))
  m <- notes_of(r)
  expect_true("WARNING: Data set WORK.C was not replaced because this step was stopped." %in% m)
  expect_true("WARNING: Data set O.C was not replaced because this step was stopped." %in% m)
})

test_that("a stopped step with two outputs keeps the existing one and writes the new one", {
  skip_without_writer()
  withr::local_options(sasonr.on_error = "sas", sasonr.step_notes = TRUE)
  d <- withr::local_tempdir()
  r <- sas_run(paste0(
    "options nosyntaxcheck;\nlibname o '",
    d,
    "';\n",
    "data a; x = 1; run;\ndata o.p; x = 1; run;\n",
    "data a b; length y $8; y = symget(' '); run;\n",
    "data o.p o.q; length y $8; y = symget(' '); run;\n",
    "data ra; set a; run;\ndata rb; set b; run;\n",
    "data rp; set o.p; run;\ndata rq; set o.q; run;\n"
  ))
  expect_identical(names(r$work$ra), "x")
  expect_identical(names(r$work$rb), "y")
  expect_identical(names(r$work$rp), "x")
  expect_identical(names(r$work$rq), "y")
  m <- notes_of(r)
  w <- m[startsWith(m, "WARNING")]
  expect_identical(
    w,
    c(
      "WARNING: The data set WORK.A may be incomplete.  When this step was stopped there were 1 observations and 1 variables.",
      "WARNING: Data set WORK.A was not replaced because this step was stopped.",
      "WARNING: The data set WORK.B may be incomplete.  When this step was stopped there were 1 observations and 1 variables.",
      "WARNING: The data set O.P may be incomplete.  When this step was stopped there were 1 observations and 1 variables.",
      "WARNING: Data set O.P was not replaced because this step was stopped.",
      "WARNING: The data set O.Q may be incomplete.  When this step was stopped there were 1 observations and 1 variables."
    )
  )
})

test_that("a DATA step with KEEP= reads only the variables it keeps", {
  skip_without_writer()
  d <- withr::local_tempdir()
  s <- sas_session()
  sas_run(
    paste0(
      "libname out '",
      d,
      "';\n",
      "data out.w; length c $6; x = 1; c = 'ab'; dt = 22354; format dt date9.; y = .a; output;\n",
      "  x = 2; c = ''; dt = .; y = 3; output; run;"
    ),
    session = s
  )
  # a new session reads the file: KEEP= and DROP= read the variables kept
  s2 <- sas_session()
  sas_run(paste0("libname out '", d, "';"), session = s2)
  r <- sas_run(
    "data a; set out.w(keep=c dt rename=(dt=d)) out.w(keep=c in=i); run;",
    session = s2
  )
  expect_identical(r$status, "ok")
  st <- s2$lib_files[["out.w"]]
  expect_identical(st$cols, c("c", "dt"))
  expect_identical(st$meta@names, c("c", "x", "dt", "y"))
  expect_identical(names(r$work$a), c("c", "d"))
  expect_identical(r$work$a$c, c("ab", "", "ab", ""))
  expect_identical(r$work$a$d, c(22354, NA, NA, NA))
  # a later step that reads every variable reads the file again
  r <- sas_run("data b; set out.w; run;", session = s2)
  expect_null(s2$lib_files[["out.w"]]$cols)
  expect_identical(r$work$b$x, c(1, 2))
  expect_identical(sas_miss_code(r$work$b$y), c(2L, NA))
  # a step whose option is not KEEP=/DROP= reads the whole member
  s3 <- sas_session()
  sas_run(paste0("libname out '", d, "';"), session = s3)
  sas_run("data c; set out.w(keep=x where=(x > 1)); run;", session = s3)
  expect_null(s3$lib_files[["out.w"]]$cols)
})

test_that("a partially read member fails loud for a reader naming other variables", {
  skip_without_writer()
  d <- withr::local_tempdir()
  s <- sas_session()
  sas_run(paste0("libname out '", d, "';\ndata out.w; x = 1; y = 2; run;"), session = s)
  s2 <- sas_session()
  sas_run(paste0("libname out '", d, "';\ndata a; set out.w(keep=x); run;"), session = s2)
  expect_identical(s2$lib_files[["out.w"]]$cols, "x")
  old <- sas_rt_active(s2)
  withr::defer(sas_rt_active(old))
  expect_error(sas_rt_ds(s2$work, "out.w", keep = c("x", "y")), class = "sasonr_unsupported")
  expect_error(sas_rt_ds(s2$work, "out.w"), class = "sasonr_unsupported")
  expect_identical(sas_rt_ds(s2$work, "out.w", keep = "x")$x, 1)
})

test_that("numeric columns are written with their missing values", {
  x <- c(1, NA, sas_na(".a"), -0, sas_na("._"), 2)
  old <- lib_haven_missing(as.double(x), sas_miss_code(x))
  new <- lib_haven_num(x)
  expect_identical(writeBin(new, raw()), writeBin(old, raw()))
  expect_identical(lib_haven_num(c(1, 2)), c(1, 2))
  expect_identical(stringi_ascii(c("a", NA, "é")), c(TRUE, TRUE, FALSE))
})

test_that("a member whose only change is .A to .B or 0 to -0 is written", {
  skip_without_writer()
  d <- withr::local_tempdir()
  s <- sas_session()
  on.exit(sas_session_close(s))
  sas_run(paste0("libname p '", d, "';\ndata p.t; x = .A; y = 0; run;"), session = s)
  r <- sas_run("data p.t; set p.t; x = .B; y = -0; run;", session = s)
  expect_identical(r$status, "ok")
  cur <- get("p.t", envir = s$work)
  expect_identical(sas_miss_code(cur$x), sas_miss_code(sas_na(".B")))
  expect_identical(1 / cur$y, -Inf)
  # a new session reads the file
  r2 <- sas_run(paste0("libname p '", d, "';\ndata w; set p.t; run;"))
  expect_identical(sas_miss_code(r2$work$w$x), sas_miss_code(sas_na(".B")))
  expect_identical(1 / r2$work$w$y, -Inf)
})

test_that("bits_identical() tells special missing values and signed zeros apart", {
  df <- function(x) data.frame(x = x)
  expect_true(bits_identical(df(c(1, NA)), df(c(1, NA))))
  expect_false(bits_identical(df(sas_na(".A")), df(sas_na(".B"))))
  expect_false(bits_identical(df(sas_na(".A")), df(NA_real_)))
  expect_false(bits_identical(df(0), df(-0)))
  expect_true(bits_identical(df(sas_na(".Z")), df(sas_na(".Z"))))
})

test_that("the package's reader gives what the haven path gives", {
  skip_without_writer()
  d <- withr::local_tempdir()
  sas_run(paste0(
    "libname p '",
    d,
    "';\n",
    "data p.t;\n",
    "  length c $12 k $3;\n",
    "  format dt date9. n 8.2;\n",
    "  label c = 'Char label';\n",
    "  input c $ k $ n dt : date9.;\n",
    "  if _n_ = 3 then n = .A;\n",
    "  if _n_ = 4 then do; n = -0; dt = .Z; end;\n",
    "  if _n_ = 5 then n = ._;\n",
    "  datalines;\n",
    "abc a1 1.25 01JAN2020\n",
    "xyz b2 . .\n",
    "uvw c3 1 15MAR1960\n",
    "rst d4 0 .\n",
    "abc a1 2 31DEC1959\n",
    ";\n"
  ))
  f <- file.path(d, "t.sas7bdat")
  read_with <- function(reader, need = NULL) {
    withr::local_options(sasonr.sas7bdat_reader = reader)
    lib_read_sas7bdat(f, "p", "t", NULL, need = need)
  }
  ours <- read_with("sasonr")
  expect_identical(serialize(ours, NULL), serialize(read_with("haven"), NULL))
  expect_identical(
    sas_miss_code(ours$data$n),
    sas_miss_code(c(1.25, NA, sas_na(".A"), 0, sas_na("._")))
  )
  expect_identical(1 / ours$data$n[4], -Inf)
  keep <- function(v) c("k", "dt")
  expect_identical(
    serialize(read_with("sasonr", keep), NULL),
    serialize(read_with("haven", keep), NULL)
  )
  # (the reader handles the file)
  vars <- c("c", "k", "dt", "n")
  expect_false(is.null(sas7bdat_values(f, vars, rep(TRUE, 4))))
  # a file the reader does not handle gives NULL: a truncated copy
  g <- file.path(d, "cut.sas7bdat")
  writeBin(readBin(f, "raw", file.size(f) - 100L), g)
  expect_null(sas7bdat_values(g, vars, rep(TRUE, 4)))
})
