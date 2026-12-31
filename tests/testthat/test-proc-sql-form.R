adsl_sql <- data.frame(
  usubjid = c("01", "02", "03", "04"),
  arm = c("A", "B", "A", "B"),
  age = c(34, 51, 47, 29)
)

test_that("sas_sql_options() builds the options and refuses others", {
  o <- sas_sql_options(outobs = 2, noprint = TRUE)
  expect_s3_class(o, "sasonr_proc_options")
  expect_identical(sasonr:::sql_options_text(sasonr:::sql_options_list(o)), "outobs=2 noprint")
  expect_identical(sasonr:::sql_options_list(list(inobs = 3)), list(inobs = 3))
  expect_identical(sasonr:::sql_options_list(NULL), list())
  expect_error(sas_sql_options(double = TRUE))
  expect_error(sas_sql_options(outobs = -1), "whole number", class = "sasonr_error")
  expect_error(sas_sql_options(outobs = 1.5), "whole number", class = "sasonr_error")
  expect_error(sas_sql_options(outobs = "2"), "one number", class = "sasonr_error")
  expect_error(sas_sql_options(print = TRUE, noprint = TRUE), "opposite", class = "sasonr_error")
  expect_error(sas_sql_options(TRUE), "by its name", class = "sasonr_error")
  expect_error(
    sasonr:::sql_options_list(list(noexec = TRUE)),
    "unsupported option",
    class = "sasonr_error"
  )
  expect_error(
    sas_proc_sql("select * from adsl;", list(adsl = adsl_sql), options = sas_means_options()),
    "sas_sql_options",
    class = "sasonr_error"
  )
})


test_that("the procedure form returns a procedure result: tables, listing, macros, log", {
  withr::local_options(sasonr.step_notes = TRUE)
  res <- sas_proc_sql(
    "create table old as select usubjid, age from adsl where age > 40;
     select arm, count(*) as n into :arms separated by ' ', :n1 - :n2
       from adsl group by arm;
     select * from adsl where arm = 'A';",
    tables = list(adsl = adsl_sql)
  )
  expect_true(S7::S7_inherits(res, sas_sql_result))
  expect_named(res@tables, "old")
  old <- res@tables$old
  expect_identical(old$usubjid, c("02", "03"), ignore_attr = TRUE)
  expect_identical(res@into[["arms"]], "A B")
  expect_identical(res@into[["n1"]], "2")
  expect_identical(res@into[["sqlobs"]], "2")
  expect_identical(res@into[["sqlrc"]], "0")
  expect_true(any(grepl(
    "Table WORK.OLD created, with 2 rows and 2 columns",
    res@events$text,
    fixed = TRUE
  )))
  expect_true(any(grepl("usubjid", sas_ods_listing(res), fixed = TRUE)))
  expect_identical(res@tables[[1]], old)
  expect_identical(res@tables$old, old)
  expect_null(res@tables$nosuch)
  expect_true(length(res@ods) >= 1L)
  expect_true(inherits(res@ods[[1]], "sasonr_ods_table"))
})

test_that("upper-case column names and aliases (SDTM style) keep their case", {
  dm <- data.frame(USUBJID = c("01", "02"), AGE = c(30, 41), ARMCD = c("A", "B"))
  res <- sas_proc_sql(
    "create table b as select * from dm;
     create table c as select USUBJID, AGE * 2 as AGE2, armcd as Arm from dm where AGE > 35;",
    tables = list(DM = dm)
  )
  expect_named(res@tables$b, c("USUBJID", "AGE", "ARMCD"))
  expect_named(res@tables$c, c("USUBJID", "AGE2", "Arm"))
  expect_identical(res@tables$c$AGE2, 82, ignore_attr = TRUE)
  s <- sas_session(work = list(DM = dm))
  withr::defer(sas_session_close(s))
  sas_run(
    "proc sql; create table c as select USUBJID, AGE * 2 as AGE2, armcd as Arm from dm where AGE > 35; quit;",
    session = s
  )
  expect_identical(res@tables$c, sas_work(s)$c, ignore_attr = TRUE)
})

test_that("the procedure form runs the same statements as a program", {
  sql <- "create table s as select arm, sum(age) as tot, calculated tot * 2 as dbl
    from adsl group by arm;
  select * from s;"
  res <- sas_proc_sql(sql, tables = list(adsl = adsl_sql), options = sas_sql_options(number = TRUE))
  s <- sas_session(work = list(adsl = adsl_sql))
  withr::defer(sas_session_close(s))
  sas_run(paste0("proc sql number;\n", sql, "\nquit;"), session = s)
  expect_identical(res@tables$s, sas_work(s)$s, ignore_attr = TRUE)
  expect_identical(sas_ods_listing(res), sas_ods_listing(s))
})

test_that("tables are named as in the SQL text; views and changed inputs are returned", {
  res <- sas_proc_sql(
    "create view v as select * from work.adsl where arm = 'B';
     insert into adsl2 set usubjid = '05', arm = 'C', age = 60;",
    tables = list(WORK.ADSL = adsl_sql, adsl2 = adsl_sql),
    options = list(noprint = TRUE)
  )
  expect_named(res@tables, "adsl2")
  expect_identical(nrow(res@tables$adsl2), 5L)
  expect_named(res@views, "v")
  expect_true(is.list(res@views$v))
  expect_error(
    sas_proc_sql("select 1 from x;", tables = list(adsl_sql)),
    "named",
    class = "sasonr_error"
  )
  expect_error(
    sas_proc_sql("select 1 from x;", tables = list(sashelp.class = adsl_sql)),
    "WORK library",
    class = "sasonr_error"
  )
  expect_error(
    sas_proc_sql("select 1 from x;", tables = list(a = adsl_sql, WORK.A = adsl_sql)),
    "twice",
    class = "sasonr_error"
  )
  expect_error(
    sas_proc_sql("select 1 from x;", tables = adsl_sql),
    "named list",
    class = "sasonr_error"
  )
  expect_error(
    sas_proc_sql("select 1 from x;", tables = list(a = 1)),
    "data frame",
    class = "sasonr_error"
  )
})

test_that("OUTOBS= and INOBS= limit the rows", {
  res <- sas_proc_sql(
    "create table a as select * from adsl; create table b as select * from adsl;",
    tables = list(adsl = adsl_sql),
    options = sas_sql_options(outobs = 3)
  )
  expect_identical(nrow(res@tables$a), 3L)
  expect_true(any(grepl("OUTOBS=3", res@events$text, fixed = TRUE)))
  res <- sas_proc_sql(
    "create table a as select * from adsl;",
    tables = list(adsl = adsl_sql),
    options = sas_sql_options(inobs = 2)
  )
  expect_identical(nrow(res@tables$a), 2L)
})

test_that("an ERROR stops the procedure form with a condition", {
  expect_error(
    sas_proc_sql("create table c as select nosuch from adsl;", tables = list(adsl = adsl_sql)),
    "nosuch",
    class = "sasonr_error"
  )
  expect_error(sas_proc_sql("select * from nosuch;"), class = "sasonr_error")
  expect_error(sas_proc_sql(c("a", "b")), "one string", class = "sasonr_error")
  expect_error(sas_proc_sql("select 1 from x; quit;"), "QUIT statement", class = "sasonr_error")
  expect_error(sas_proc_sql("select &x from y;"), class = "sasonr_unsupported")
  expect_error(
    sas_proc_sql("select 1 from x;", .settings = list()),
    "sas_settings",
    class = "sasonr_error"
  )
})

test_that("the old session-first call is refused", {
  s <- sas_session(work = list(adsl = adsl_sql))
  withr::defer(sas_session_close(s))
  expect_error(sas_proc_sql(s, "select * from adsl;"), "takes no session", class = "sasonr_error")
})

test_that("the step form runs in the session: WORK, macro variables, log", {
  withr::local_options(sasonr.step_notes = TRUE, sasonr.on_error = "sas")
  s <- sas_session(work = list(adsl = adsl_sql))
  withr::defer(sas_session_close(s))
  s |>
    sas_proc_step(sas_proc_sql(
      "create table b as select * from adsl where arm = 'B';
       select count(*) into :nb trimmed from b;",
      options = sas_sql_options(noprint = TRUE)
    ))
  expect_identical(sas_work(s)$b$usubjid, c("02", "04"))
  expect_identical(sas_macro_vars(s)$nb, "2")
  expect_true(any(grepl("Table WORK.B created", sas_log(s, echo = FALSE), fixed = TRUE)))
  # same as the step of a program
  r <- sas_run(
    "proc sql noprint;\ncreate table b as select * from adsl where arm = 'B';\nquit;",
    session = sas_session(work = list(adsl = adsl_sql))
  )
  expect_identical(sas_work(s)$b, r$work$b)
  # an ERROR goes to the log of the session (the batch error handling)
  s |> sas_proc_step(sas_proc_sql("create table c as select nosuch from adsl;"))
  expect_true(any(grepl("^ERROR", sas_log(s, echo = FALSE))))
  # the SQL text is checked as in the procedure form
  expect_error(
    sas_proc_step(s, sas_proc_sql("select * from adsl; quit; data z; x = 1; run;")),
    "QUIT statement",
    class = "sasonr_error"
  )
  expect_null(sas_work(s)$z)
  expect_error(
    sas_proc_step(s, sas_proc_sql("select * from adsl;", tables = list(adsl = adsl_sql))),
    "not taken inside",
    class = "sasonr_error"
  )
  expect_error(
    sas_proc_step(s, sas_proc_sql("select * from adsl;", .settings = sas_settings())),
    "given by `sas_proc_step()`",
    class = "sasonr_error",
    fixed = TRUE
  )
  expect_error(
    sas_proc_step(s, sas_proc_sql("select * from adsl;", options = list(noexec = TRUE))),
    class = "sasonr_error"
  )
})

test_that("sas_proc_step parses the SQL text once", {
  s <- sas_session(work = list(adsl = adsl_sql))
  withr::defer(sas_session_close(s))
  orig <- sasonr:::parse_program
  n <- 0L
  local_mocked_bindings(
    parse_program = function(...) {
      n <<- n + 1L
      orig(...)
    }
  )
  local_mocked_bindings(
    script_sql_chunks = function(...) {
      rlang::abort("the SQL text was split again")
    }
  )
  s |> sas_proc_step(sas_proc_sql("select * from adsl;"))
  expect_identical(n, 1L)
})

test_that("a script writes PROC SQL as sas_proc_step(sas_proc_sql()) and runs it back", {
  prog <- "data a; x = 1; output; x = 2; output; run;
proc sql outobs=1 noprint;
  create table b as select * from a;
  select count(*) into :n from a;
quit;
proc sql;
  create view v as select x * 2 as y from a;
  create table c as select * from v;
  select * from c;
quit;
"
  ref <- sas_run(prog)
  sc <- sas_script(sas_translate(prog))
  txt <- paste(as.character(sc), collapse = "\n")
  expect_match(txt, "options = sas_sql_options(outobs = 1, noprint = TRUE)", fixed = TRUE)
  env <- new.env(parent = globalenv())
  eval(parse(text = txt), envir = env)
  expect_identical(sas_work(env$s), ref$work)
  expect_identical(sas_ods_listing(env$s), sas_ods_listing(ref))
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(ref, echo = FALSE))
  )
})

test_that("a SQL step followed by open code matches sas_run()", {
  prog <- paste(
    "data a; x = 1; output; x = 2; output; run;",
    "proc sql outobs = 1 noprint; create table b as select * from a; quit;",
    "data c; set b; y = x * 2; run;",
    sep = "\n"
  )
  ref <- sas_run(prog)
  sc <- sas_script(sas_translate(prog))
  env <- new.env(parent = globalenv())
  eval(parse(text = as.character(sc)), envir = env)
  expect_identical(sas_work(env$s), ref$work)
  expect_identical(
    as.character(sas_log(env$s, echo = FALSE)),
    as.character(sas_log(ref, echo = FALSE))
  )
  expect_identical(sas_ods_listing(env$s), sas_ods_listing(ref))
})

test_that("sas_deferred() runs a PROC SQL step statement by statement", {
  withr::local_options(sasonr.on_error = "sas")
  s <- sas_session(work = list(a = data.frame(x = c(1, 2))))
  withr::defer(sas_session_close(s))
  s |>
    sas_deferred(
      .sas_src = sas_src(
        1:4,
        "proc sql;\ncreate table e as select nosuch from a;\ncreate table b as select x from a;\nquit;"
      )
    )
  # the ERROR of one statement leaves the next to run (as in a program)
  r <- sas_run(
    "proc sql;\ncreate table e as select nosuch from a;\ncreate table b as select x from a;\nquit;",
    session = sas_session(work = list(a = data.frame(x = c(1, 2))))
  )
  expect_identical(sas_work(s)$b, r$work$b)
})

test_that("the options of a PROC SQL statement map to sas_sql_options()", {
  f <- sasonr:::script_sql_options_call
  expect_identical(f(""), list(call = NULL))
  expect_identical(
    f("OUTOBS = 5 nonumber")$call,
    quote(sas_sql_options(outobs = 5, nonumber = TRUE))
  )
  expect_null(f("feedback"))
  expect_null(f("double"))
  expect_null(f("outobs=abc"))
  expect_null(f("print noprint"))
})

test_that("PROC SQL options without their effect fail loud, in a program and in sas_sql_options()", {
  d <- "data a; x = 1; run; "
  for (o in c(
    "double",
    "flow",
    "feedback",
    "noerrorstop",
    "sortmsg",
    "sortseq=ebcdic",
    "nowarnrecurs",
    "warn",
    "loops=5",
    "undo_policy=none",
    "noexec"
  )) {
    expect_error(
      sas_run(paste0(d, "proc sql ", o, "; select * from a; quit;")),
      class = "sasonr_unsupported"
    )
    expect_error(
      sas_run(paste0(d, "proc sql; reset ", o, "; select * from a; quit;")),
      class = "sasonr_unsupported"
    )
    nm <- sub("=.*", "", o)
    expect_error(
      sasonr:::sql_options_list(stats::setNames(list(TRUE), nm)),
      class = "sasonr_error"
    )
  }
  # the defaults and the options that leave the output alone are accepted
  ok <- "nodouble noflow nofeedback errorstop remerge nosortmsg warnrecurs exec stimer threads"
  r <- sas_run(paste0(d, "proc sql ", ok, "; create table b as select * from a; quit;"))
  expect_identical(r$work$b$x, 1)
  expect_identical(
    sasonr:::script_sql_options_call(ok)$call,
    quote(sas_sql_options(
      nodouble = TRUE,
      noflow = TRUE,
      nofeedback = TRUE,
      errorstop = TRUE,
      remerge = TRUE,
      nosortmsg = TRUE,
      warnrecurs = TRUE,
      exec = TRUE,
      stimer = TRUE,
      threads = TRUE
    ))
  )
})

test_that("an UPDATE that only changes .A to .B or 0 to -0 returns the table", {
  q <- sas_proc_sql(
    "update a set x = .B; update b set y = -0;",
    tables = list(a = data.frame(x = sas_na(".A")), b = data.frame(y = 0))
  )
  expect_setequal(names(q@tables), c("a", "b"))
  expect_identical(sas_miss_code(q@tables$a$x), sas_miss_code(sas_na(".B")))
})
