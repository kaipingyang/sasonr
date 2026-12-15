paging_run <- function(code, start = 24L) {
  withr::local_options(
    sasonr.center = FALSE,
    sasonr.step_notes = TRUE,
    sasonr.log_start_lines = start
  )
  sas_run(code)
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
