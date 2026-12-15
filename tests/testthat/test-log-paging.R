paging_run <- function(code, start = 24L, ...) {
  withr::local_options(
    sasonr.center = FALSE,
    sasonr.step_notes = TRUE,
    sasonr.log_start_lines = start
  )
  sas_run(code, ...)
}

test_that("a log of several pages gets a page header at the top of each page", {
  r <- paging_run(paste(
    "options nodate nonumber ps=20 ls=80;",
    "data _null_;",
    "  do i = 1 to 45;",
    "    put 'line ' i;",
    "  end;",
    "run;",
    "data _null_;",
    "  put 'after';",
    "run;",
    sep = "\n"
  ))
  out <- as.character(unclass(sas_log(r, echo = FALSE)))
  out <- out[!startsWith(out, "NOTE:") & nzchar(out)]
  hdr <- "\fThe sasonr System"
  expect_equal(
    out,
    c(
      hdr,
      paste("line", 1:12),
      hdr,
      paste("line", 13:30),
      hdr,
      paste("line", 31:45),
      hdr,
      "after"
    )
  )
  # the view with the echo: each page holds PAGESIZE lines with its header
  full <- as.character(unclass(sas_log(r, echo = TRUE)))
  expect_equal(sum(startsWith(full, "\f")), 4L)
})

test_that("the first page holds the start-up lines; PAGESIZE= applies after its OPTIONS statement", {
  code <- paste0(
    "options nodate nonumber ps=60 ls=80;\n",
    paste0("data b", 1:10, "; x = ", 1:10, "; run;", collapse = "\n")
  )
  full <- as.character(unclass(sas_log(paging_run(code), echo = TRUE)))
  # 24 start-up lines and the OPTIONS line, then 8 lines a step (echo,
  # blank, NOTE, and the timing block and blank line of a batch log): the 60th
  # line is the 5th step's NOTE, the header comes before its timing block
  h <- which(startsWith(full, "\f"))
  expect_equal(length(h), 1L)
  expect_equal(
    full[h + -3:2],
    c(
      "6          data b5; x = 5; run;",
      "",
      "NOTE: The data set WORK.B5 has 1 observations and 1 variables.",
      "\fThe sasonr System",
      "",
      "7          data b6; x = 6; run;"
    )
  )
  # no start-up lines (the default): the 60 lines are reached in the 8th step
  full0 <- as.character(unclass(sas_log(paging_run(code, start = 0L), echo = TRUE)))
  h0 <- which(startsWith(full0, "\f"))
  expect_equal(length(h0), 1L)
  expect_equal(full0[h0 + 2L], "10         data b9; x = 9; run;")
})

test_that("what the log paging does not model fails loud", {
  long <- paste(rep("data _null_; x = 1; run;", 30), collapse = "\n")
  expect_error(
    paging_run(paste("options date ps=20 ls=80;", long, sep = "\n")),
    "DATE or NUMBER",
    class = "sasonr_unsupported"
  )
  expect_error(
    paging_run(paste(
      "options nodate nonumber ps=20 ls=80;",
      "proc sql; create table a (x num); quit;",
      long,
      sep = "\n"
    )),
    class = "sasonr_unsupported"
  )
  expect_error(
    paging_run(paste(
      "options nodate nonumber ps=20 ls=80;",
      strrep("data a; x = 1; run; data b; x = 2; run;\n", 15),
      sep = "\n"
    )),
    class = "sasonr_unsupported"
  )
})

test_that("the Physical Name of the LIBNAME NOTE wraps on lines of its own", {
  phys <- sasonr:::lib_physical_lines
  # a path that fits stays on the line of its name
  expect_equal(phys("/p/lib", ls = 64L), list(lines = "/p/lib", known = TRUE))
  # without blanks: LINESIZE - 6 columns a line
  x <- phys(paste0("/", strrep("x", 120)), ls = 64L)
  expect_equal(nchar(x$lines), c(58L, 58L, 5L))
  expect_true(x$known)
  # with blanks: cut after the last blank within the columns
  y <- phys(
    paste0(
      "/",
      strrep("q", 115),
      "/data/a dir with blanks in its name that is long enough to wrap twice"
    ),
    ls = 64L
  )
  expect_equal(
    y$lines,
    c(
      paste0("/", strrep("q", 57)),
      strrep("q", 58),
      "/data/a dir with blanks in its name that is long enough",
      "to wrap twice"
    )
  )
  # a doubled blank: where the cut goes is not known
  expect_false(phys(paste0("/", strrep("z", 70), "  a"), ls = 64L)$known)
})

test_that("a log with a LIBNAME NOTE is paged, also when its path wraps", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  dir.create(strrep("d", 150))
  long <- paste(rep("data _null_; x = 1; run;", 30), collapse = "\n")
  r <- paging_run(paste0(
    "options nodate nonumber ps=20 ls=64;\n",
    "libname lib \"%sysfunc(repeat(d, 149))\" access=readonly;\n",
    long
  ))
  full <- as.character(unclass(sas_log(r, echo = TRUE)))
  i <- which(full == "      Physical Name:")
  expect_length(i, 1L)
  # the pieces of the full path (a page header may fall among them)
  rest <- full[-seq_len(i)]
  hdr <- startsWith(rest, "\f")
  rest <- rest[!(hdr | c(FALSE, utils::head(hdr, -1L)))]
  pieces <- rest[seq_len(match(FALSE, startsWith(rest, "      ")) - 1L)]
  expect_gt(length(pieces), 2L)
  expect_equal(
    paste(substring(pieces, 7L), collapse = ""),
    normalizePath(strrep("d", 150))
  )
  expect_true(all(nchar(full) <= 64L))
  expect_gt(sum(startsWith(full, "\f")), 1L)
  # a path with a doubled blank: the page headers are not modelled
  dir.create(paste0(strrep("e", 80), "  e"))
  expect_error(
    paging_run(paste0(
      "options nodate nonumber ps=20 ls=64;\n",
      "libname lib \"%sysfunc(repeat(e, 79))  e\" access=readonly;\n",
      long
    )),
    "doubled blanks",
    class = "sasonr_unsupported"
  )
})

test_that("without the step NOTEs the page headers are not modelled", {
  withr::local_options(sasonr.step_notes = FALSE, sasonr.log_start_lines = 24L)
  long <- paste(rep("data _null_; x = 1; run;", 30), collapse = "\n")
  expect_error(
    sas_run(paste("options nodate nonumber ps=20;", long, sep = "\n")),
    "step_notes",
    class = "sasonr_unsupported"
  )
})

test_that("a short log whose lines are not all known runs without page headers", {
  r <- paging_run("options ps=60; data a; x = 1; run; proc sql; select 1 as x from a; quit;")
  expect_false(any(startsWith(unclass(sas_log(r, echo = TRUE)), "\f")))
})

test_that("a log that stays on one page is unchanged", {
  r <- paging_run("options nodate nonumber ps=60; data a; x = 1; run;")
  expect_false(any(startsWith(unclass(sas_log(r, echo = TRUE)), "\f")))
})

test_that("PROC SQL steps: the timing lines follow the QUIT line", {
  code <- paste(
    "options nodate nonumber ps=20 ls=100;",
    "data a;",
    "  do id = 1 to 6;",
    "    grp = mod(id, 3);",
    "    output;",
    "  end;",
    "run;",
    "/* one table */",
    "proc sql;",
    "  create table t1 as",
    "    select grp, count(*) as n",
    "      from a",
    "      group by grp;",
    "quit;",
    "proc sql noprint;",
    "  select count(distinct grp) into :ngrp",
    "    from a;",
    "quit;",
    "%put NOTE: groups &ngrp;",
    "proc sql;",
    "  create table t2 as select * from a where id > 2;",
    "  create table t3 as select * from t2;",
    "quit;",
    sep = "\n"
  )
  full <- as.character(unclass(sas_log(paging_run(code, start = 21L), echo = TRUE)))
  hdr <- "\fThe sasonr System"
  # 21 start-up lines and the OPTIONS line fill page 1; page 2: the DATA
  # step (6 echo lines, blank, NOTE, 4 timing lines and a blank) and the
  # first 5 lines of the first PROC SQL step
  h <- which(full == hdr)
  expect_equal(length(h), 3L)
  expect_equal(
    full[h[2] + 2:5],
    c(
      "13               group by grp;",
      "NOTE: Table WORK.T1 created, with 3 rows and 2 columns.",
      "",
      "14         quit;"
    )
  )
  # page 3: QUIT, its timing lines, the second step (no NOTE, no blank line)
  # and its timing lines fill the page; the %PUT line starts page 4
  expect_equal(full[h[3] + 2L], "19         %put NOTE: groups &ngrp;")
  # the CREATE TABLE ... AS NOTE is followed by a blank line
  expect_equal(
    full[h[3] + 5:7],
    c(
      "21           create table t2 as select * from a where id > 2;",
      "NOTE: Table WORK.T2 created, with 4 rows and 2 columns.",
      ""
    )
  )
})

test_that("PROC SQL statements whose log lines are not modelled fail loud", {
  long <- paste(rep("data _null_; x = 1; run;", 30), collapse = "\n")
  expect_error(
    paging_run(paste(
      "options nodate nonumber ps=20 ls=80;",
      "proc sql; create table a (x num); insert into a values(1); quit;",
      long,
      sep = "\n"
    )),
    "PROC SQL CREATE COLS",
    class = "sasonr_unsupported"
  )
  # a join without an equality of two columns (a Cartesian product, with a
  # NOTE of its own in the log)
  expect_error(
    paging_run(paste(
      "options nodate nonumber ps=20 ls=80;",
      "data a; x = 1; run;",
      "data b; y = 2; run;",
      "proc sql;",
      "  create table c as select * from a, b where x < y;",
      "quit;",
      long,
      sep = "\n"
    )),
    "JOIN WITHOUT EQUALITY",
    class = "sasonr_unsupported"
  )
  # QUIT on the line of another statement
  expect_error(
    paging_run(paste(
      "options nodate nonumber ps=20 ls=80;",
      "data a; x = 1; run;",
      "proc sql;",
      "  create table b as select * from a; quit;",
      long,
      sep = "\n"
    )),
    "QUIT",
    class = "sasonr_unsupported"
  )
})

test_that("a NOTE or WARNING longer than LINESIZE wraps at blanks", {
  run <- function(code) {
    as.character(unclass(sas_log(paging_run(code), echo = FALSE)))
  }
  # a NOTE of exactly LINESIZE columns stays on one line; one column more
  # wraps, continued 6 columns in
  out <- run(paste(
    "options ls=64;",
    "data abc; x = 1; y = 2; output; output; output; run;",
    "data abcd; set abc; run;",
    "data abcde; set abcd; run;",
    sep = "\n"
  ))
  expect_true("NOTE: The data set WORK.ABCD has 3 observations and 2 variables." %in% out)
  expect_true(all(
    c("NOTE: The data set WORK.ABCDE has 3 observations and 2", "      variables.") %in% out
  ))
  # a line that goes on holds at most LINESIZE - 1 columns; a WARNING goes on
  # 9 columns in
  out <- run(paste(
    "options ls=64;",
    "data w; length s $5; s = catx(' ', 'abcdef', 'ghi'); run;",
    sep = "\n"
  ))
  w <- which(startsWith(out, "WARNING: In a call to the CATX"))
  expect_equal(
    out[w + 0:2],
    c(
      "WARNING: In a call to the CATX function, the buffer allocated",
      "         for the result was not long enough to contain the",
      "         concatenation of all the arguments. The correct result"
    )
  )
  expect_true(all(nchar(out) <= 64L))
})

# The log of a session (every submission) with the echo, as plain lines.
session_log <- function(s) as.character(unclass(sas_log(session = s, echo = TRUE)))

# A log line without its echo line number (each submission numbers its own
# program lines).
unnumbered <- function(x) sub("^\\d+ +(! )?", "", x)

test_that("the log line count runs on over the submissions of a session", {
  withr::local_options(
    sasonr.center = FALSE,
    sasonr.step_notes = TRUE,
    sasonr.log_start_lines = 24L
  )
  parts <- c(
    "options nodate nonumber ps=20 ls=80;\ndata a; do i = 1 to 3; output; end; run;",
    "data b; set a; y = i * 2; run;\ndata c; x = 1; run;",
    "proc print data=b; run;",
    "data d; set b; run;\ndata e; set c; run;\ndata f; x = 2; run;",
    "proc sort data=b out=g; by descending y; run;\ndata h; set g; run;"
  )
  one <- sas_session()
  on.exit(sas_session_close(one), add = TRUE)
  sas_run(paste(parts, collapse = "\n"), session = one)
  ref <- session_log(one)
  several <- sas_session()
  on.exit(sas_session_close(several), add = TRUE)
  for (p in parts) {
    sas_run(p, session = several)
  }
  got <- session_log(several)
  # the page headers fall on the same lines; the lines differ only in the
  # echo line numbers
  expect_gt(sum(startsWith(ref, "\f")), 3L)
  expect_equal(which(startsWith(got, "\f")), which(startsWith(ref, "\f")))
  expect_equal(unnumbered(got), unnumbered(ref))
  # the log of one submission holds the page headers that fall in it
  r <- sas_run("data z; x = 3; run;", session = several)
  sub_log <- as.character(unclass(sas_log(r, echo = TRUE)))
  all_log <- session_log(several)
  expect_equal(tail(all_log, length(sub_log)), sub_log)
})

test_that("PAGESIZE= set in a later submission counts the lines of the earlier ones", {
  withr::local_options(sasonr.center = FALSE, sasonr.step_notes = TRUE)
  parts <- c(
    paste0("data a", 1:4, "; x = ", 1:4, "; run;", collapse = "\n"),
    "options nodate nonumber ps=20;\ndata b; x = 1; run;",
    paste0("data c", 1:4, "; x = ", 1:4, "; run;", collapse = "\n")
  )
  one <- sas_session()
  on.exit(sas_session_close(one), add = TRUE)
  sas_run(paste(parts, collapse = "\n"), session = one)
  several <- sas_session()
  on.exit(sas_session_close(several), add = TRUE)
  for (p in parts) {
    sas_run(p, session = several)
  }
  ref <- session_log(one)
  got <- session_log(several)
  expect_gt(sum(startsWith(ref, "\f")), 1L)
  expect_equal(unnumbered(got), unnumbered(ref))
})

test_that("the step verbs of a session go on counting the log lines", {
  withr::local_options(sasonr.center = FALSE, sasonr.step_notes = TRUE)
  first <- paste0(
    "options nodate nonumber ps=20 ls=80;\n",
    paste0("data a", 1:3, "; x = ", 1:3, "; run;", collapse = "\n")
  )
  print_step <- "proc print data=a3; run;"
  last <- paste0("data b", 1:4, "; x = ", 1:4, "; run;", collapse = "\n")
  one <- sas_session()
  on.exit(sas_session_close(one), add = TRUE)
  sas_run(paste(first, print_step, last, sep = "\n"), session = one)
  verbs <- sas_session()
  on.exit(sas_session_close(verbs), add = TRUE)
  sas_run(first, session = verbs)
  sas_proc_step(verbs, sas_proc_print(data = "a3"), .sas_src = sas_src(1L, print_step))
  sas_run(last, session = verbs)
  ref <- session_log(one)
  got <- session_log(verbs)
  expect_gt(sum(startsWith(ref, "\f")), 1L)
  expect_equal(unnumbered(got), unnumbered(ref))
  # a global statement: a submission with no line but its echo
  expect_no_error(sas_title(verbs, "", .sas_src = sas_src(1L, "title;")))
})

test_that("a submission whose log lines are not known stops the paging that needs them", {
  withr::local_options(sasonr.center = FALSE, sasonr.step_notes = TRUE)
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  # a PROC SQL statement whose log lines are not modelled, on a short log
  sas_run(
    "options nodate nonumber ps=60; proc sql; create table t (x num); quit;",
    session = s
  )
  long <- paste(rep("data _null_; x = 1; run;", 20), collapse = "\n")
  expect_error(sas_run(long, session = s), "not all known", class = "sasonr_unsupported")
})

test_that("OPTIONS PAGESIZE= breaks the page after submissions not known one for one", {
  withr::local_options(sasonr.center = FALSE, sasonr.step_notes = TRUE)
  # PAGESIZE=MAX: a PROC SQL statement whose log lines are not modelled, then
  # more program lines than the PAGESIZE= set later; in the next submission
  # OPTIONS PAGESIZE= finds the page full and a page header follows it
  # (measured: a -stdio session after PAGESIZE=MAX submissions)
  steps <- paste0("data a", 1:25, "; x = ", 1:25, "; run;", collapse = "\n")
  after <- paste(
    "options nodate nonumber ps=20;",
    paste0("data b", 1:6, "; x = ", 1:6, "; run;", collapse = "\n"),
    sep = "\n"
  )
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_run(paste("proc sql; create table t (x num); quit;", steps, sep = "\n"), session = s)
  sas_run(after, session = s)
  got <- session_log(s)
  # the same submission after a known log of more than 20 lines
  ref_s <- sas_session()
  on.exit(sas_session_close(ref_s), add = TRUE)
  sas_run(steps, session = ref_s)
  sas_run(after, session = ref_s)
  ref <- session_log(ref_s)
  from <- function(l) l[grep("options nodate nonumber ps=20;", l, fixed = TRUE):length(l)]
  expect_true(startsWith(from(got)[2L], "\f"))
  expect_gt(sum(startsWith(from(ref), "\f")), 2L)
  expect_equal(unnumbered(from(got)), unnumbered(from(ref)))
  # a later submission goes on counting
  sas_run("data c; x = 1; run;", session = s)
  sas_run("data c; x = 1; run;", session = ref_s)
  expect_equal(unnumbered(from(session_log(s))), unnumbered(from(session_log(ref_s))))
  # too few lines before PAGESIZE=: the count stays unknown
  short <- sas_session()
  on.exit(sas_session_close(short), add = TRUE)
  sas_run("proc sql; create table t (x num); quit;", session = short)
  long <- paste(rep("data _null_; x = 1; run;", 20), collapse = "\n")
  expect_error(
    sas_run(paste("options nodate nonumber ps=60;", long, sep = "\n"), session = short),
    "not all known",
    class = "sasonr_unsupported"
  )
})

test_that("a pharma table program runs twice in one session", {
  skip_if_not_installed("pharmaverseadam")
  skip_if_not_installed("haven", "2.6.0")
  pharma <- test_path("..", "..", "pharma")
  skip_if_not(dir.exists(pharma), "the pharma examples are not in this tree")
  withr::local_options(sasonr.center = FALSE, sasonr.step_notes = TRUE)
  # the reference data sets of the first 60 subjects, as the program reads
  # them (LIBNAME ADAM)
  setup <- new.env()
  sys.source(file.path(pharma, "setup_data.R"), envir = setup)
  ref <- withr::local_tempdir()
  adsl <- utils::head(pharmaverseadam::adsl, 60L)
  adae <- pharmaverseadam::adae[pharmaverseadam::adae$USUBJID %in% adsl$USUBJID, ]
  setup$pharma_write_sas(adsl, file.path(ref, "adsl.sas7bdat"), "adsl")
  setup$pharma_write_sas(adae, file.path(ref, "adae.sas7bdat"), "adae")
  prog <- file.path(pharma, "tfl", "t_ae_soc_pt", "t_ae_soc_pt.sas")
  code <- paste(readLines(prog), collapse = "\n")
  first <- paste0("%let adamrefdir = ", ref, ";")
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_run(first, session = s)
  r1 <- sas_run(code, session = s)
  r2 <- sas_run(code, session = s)
  expect_equal(r1$status, "ok")
  expect_equal(r2$status, "ok")
  expect_equal(r2$work$final, r1$work$final)
  # one count over both runs: the pages of the program written twice
  one <- sas_session()
  on.exit(sas_session_close(one), add = TRUE)
  sas_run(paste(first, code, code, sep = "\n"), session = one)
  ref_log <- session_log(one)
  expect_gt(sum(startsWith(ref_log, "\f")), 1L)
  expect_equal(unnumbered(session_log(s)), unnumbered(ref_log))
})

test_that("PROC steps stopped by an ERROR: two blank lines before the next step", {
  code <- paste(
    "/* PROC steps stopped by an ERROR */",
    "",
    "",
    "",
    "options nodate nonumber ps=20 ls=132;",
    "data a;",
    "  x = 1;",
    "run;",
    "proc sort data=nosuch;",
    "  by x;",
    "run;",
    "data b;",
    "  x = 2;",
    "run;",
    "proc print data=nosuch2;",
    "run;",
    "/* a comment between two steps */",
    "proc freq data=a;",
    "  tables nosuchvar;",
    "run;",
    "%put between;",
    "title 'x';",
    "data c;",
    "  x = 3;",
    "run;",
    "proc print data=a;",
    "  var nosuchvar;",
    "run;",
    "proc sort data=a;",
    "  by nosuchvar;",
    "run;",
    "proc print data=nosuch3;",
    "run;",
    "%put last;",
    sep = "\n"
  )
  full <- as.character(unclass(sas_log(paging_run(code, on_error = "sas"), echo = TRUE)))
  # the timing block of a stopped PROC step has no blank line after it; two
  # blank lines come before the first line of the next step, after the
  # lines between the steps
  k <- which(startsWith(full, "18         proc freq"))
  expect_equal(full[k - 3:1], c("17         /* a comment between two steps */", "", ""))
  k <- which(startsWith(full, "23         data c;"))
  expect_equal(full[k - 3:1], c("22         title 'x';", "", ""))
  # the first line after each page header
  h <- which(startsWith(full, "\f"))
  first <- vapply(h, function(i) full[i + which(nzchar(full[-seq_len(i)]))[1L]], "")
  expect_equal(
    first,
    c(
      "6          data a;",
      "12         data b;",
      "16         run;",
      "21         %put between;",
      "27           var nosuchvar;",
      "32         proc print data=nosuch3;"
    )
  )
})

test_that("a DATA step stopped by an ERROR and steps in syntax-check mode are paged", {
  code <- paste(
    "/* a DATA step stopped by an ERROR */",
    "",
    "",
    "",
    "options nodate nonumber ps=20 ls=132;",
    "data a;",
    "  x = 1;",
    "run;",
    "data b;",
    "  set nosuch;",
    "  y = x + 1;",
    "run;",
    "data c;",
    "  set a;",
    "run;",
    "proc print data=a;",
    "run;",
    "proc means data=a;",
    "  var x;",
    "run;",
    "proc sort data=a out=s;",
    "  by x;",
    "run;",
    "title 'after';",
    "data d;",
    "  x = 2;",
    "run;",
    "%put done;",
    "data e;",
    "  set nosuch2;",
    "run;",
    "proc freq data=a;",
    "  tables x;",
    "run;",
    sep = "\n"
  )
  full <- as.character(unclass(sas_log(paging_run(code, on_error = "sas"), echo = TRUE)))
  h <- which(startsWith(full, "\f"))
  first <- vapply(h, function(i) full[i + which(nzchar(full[-seq_len(i)]))[1L]], "")
  expect_equal(
    first,
    c(
      "6          data a;",
      "      This prevents execution of subsequent data modification statements.",
      "17         run;",
      "21         proc sort data=a out=s;",
      "28         %put done;",
      "33           tables x;"
    )
  )
})

test_that("an ERROR whose place in the log is not modelled fails loud", {
  long <- paste(rep("data _null_; x = 1; run;", 30), collapse = "\n")
  expect_error(
    paging_run(
      paste(
        "options nodate nonumber ps=20 ls=132;",
        "data a; x = 1; run;",
        "data b; set a(keep=nosuch); run;",
        long,
        sep = "\n"
      ),
      on_error = "sas"
    ),
    "not modelled",
    class = "sasonr_unsupported"
  )
})

test_that("a stopped PROC step at the end of a session submission: the next step gets the blank lines", {
  withr::local_options(
    sasonr.center = FALSE,
    sasonr.step_notes = TRUE,
    sasonr.log_start_lines = 24L
  )
  parts <- c(
    "options nodate nonumber ps=20 ls=132;\ndata a; x = 1; run;\nproc print data=nosuch; run;",
    "%put between;",
    "data b; x = 2; run;\nproc print data=nosuch2; run;",
    paste(rep("data c; x = 3; run;", 8), collapse = "\n")
  )
  one <- sas_session()
  on.exit(sas_session_close(one), add = TRUE)
  sas_run(paste(parts, collapse = "\n"), session = one, on_error = "sas")
  ref <- session_log(one)
  several <- sas_session()
  on.exit(sas_session_close(several), add = TRUE)
  for (p in parts) {
    sas_run(p, session = several, on_error = "sas")
  }
  got <- session_log(several)
  expect_gt(sum(startsWith(ref, "\f")), 2L)
  expect_equal(which(startsWith(got, "\f")), which(startsWith(ref, "\f")))
  expect_equal(unnumbered(got), unnumbered(ref))
  k <- which(unnumbered(got) == "data b; x = 2; run;")
  expect_equal(got[k - 2:1], c("", ""))
})
