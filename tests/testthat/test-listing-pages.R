pages_data <- "
data a;
  do x = 1 to 2;
    output;
  end;
run;
"
pages_prog <- paste0(
  pages_data,
  "proc print data=a;
run;
proc means data=a n;
  var x;
run;
"
)
fdl_blank <- "options formdlim=' ';"

test_that("under FORMDLIM='' (the default) a form feed starts each page after the first", {
  r <- sas_run(pages_prog)
  expect_identical(
    r$listing,
    c(
      "Obs    x",
      "",
      " 1     1",
      " 2     2",
      "\fThe MEANS Procedure",
      "",
      "Analysis Variable : x",
      "",
      "N",
      "-",
      "2",
      "-"
    )
  )
  # the console form: one blank line between the pages
  expect_identical(
    sas_ods_listing(r),
    c("Obs    x", "", " 1     1", " 2     2", "", "The MEANS Procedure", r$listing[6:12])
  )
})

test_that("under a one-character FORMDLIM= every page starts with the delimiter line between two blank lines", {
  r <- sas_run(paste("options formdlim='*' linesize=80;", pages_prog))
  hdr <- c(" ", strrep("*", 80), " ")
  expect_identical(
    r$listing,
    c(
      hdr,
      "Obs    x",
      "",
      " 1     1",
      " 2     2",
      hdr,
      sub("^\f", "", sas_run(pages_prog)$listing[5:12])
    )
  )
  r <- sas_run(paste(fdl_blank, pages_prog))
  expect_identical(r$listing[1:4], c(" ", strrep(" ", 132), " ", "Obs    x"))
  expect_identical(sum(r$listing == strrep(" ", 132)), 2L)
})

test_that("the TITLE lines and one blank line head every page", {
  r <- sas_run(paste("title 'First'; title3 'Third';", pages_prog))
  expect_identical(
    r$listing,
    c(
      "First",
      "",
      "Third",
      "",
      "Obs    x",
      "",
      " 1     1",
      " 2     2",
      "\fFirst",
      "",
      "Third",
      "",
      "The MEANS Procedure",
      "",
      "Analysis Variable : x",
      "",
      "N",
      "-",
      "2",
      "-"
    )
  )
})

test_that("CENTER centres the lines of each page; the form feed stays the first character", {
  withr::local_options(sasonr.center = TRUE)
  r <- sas_run(paste("options linesize=80; title 'T';", pages_prog))
  expect_identical(r$listing[1:2], c(paste0(strrep(" ", 39), "T"), ""))
  at <- which(startsWith(r$listing, "\f"))
  expect_identical(r$listing[at], paste0("\f", strrep(" ", 39), "T"))
  expect_identical(r$listing[at + 2L], paste0(strrep(" ", 30), "The MEANS Procedure"))
})

test_that("the pages within a procedure's output repeat the TITLE lines", {
  # PROC FREQ: the CMH statistics start a page
  cmh <- "
data strat;
  input center $ arm $ resp $ n;
  datalines;
1 New Yes 9
1 New No 3
1 Old Yes 4
1 Old No 8
2 New Yes 12
2 New No 2
2 Old Yes 5
2 Old No 7
;
run;
proc freq data=strat;
  tables center*arm*resp / cmh;
  weight n;
  title 'CMH';
run;
"
  # (the statistics outside the strict registry: their warnings are muffled)
  r <- withr::with_options(
    list(sasonr.strict = FALSE),
    withCallingHandlers(sas_run(cmh), sasonr_strict_warning = function(w) {
      invokeRestart("muffleWarning")
    })
  )
  at <- which(startsWith(r$listing, "\f"))
  expect_length(at, 1L)
  expect_identical(
    r$listing[at + 0:4],
    c("\fCMH", "", "The FREQ Procedure", "", "Summary Statistics for arm by resp")
  )
  expect_identical(r$listing[1:3], c("CMH", "", "The FREQ Procedure"))
  # PROC UNIVARIATE: the page of each analysis variable
  r <- sas_run(paste0(
    pages_data,
    "data a; set a; y = x * 2; run; title 'U'; proc univariate data=a; var x y; run;"
  ))
  at <- which(startsWith(r$listing, "\f"))
  expect_length(at, 1L)
  expect_identical(r$listing[1:4], c("U", "", "The UNIVARIATE Procedure", "Variable:  x"))
  expect_identical(r$listing[at + 0:3], c("\fU", "", "The UNIVARIATE Procedure", "Variable:  y"))
})

test_that("PROC FREQ and PROC COMPARE BY groups start pages under the TITLE lines", {
  by <- "options formdlim=' ';
title 'Page Title'; title3 'Third Line';
data b;
  do g = 1 to 2;
    do id = 1 to 2;
      x = id + g;
      output;
    end;
  end;
run;
data c;
  set b;
  if id = 2 then x = x + 1;
run;
"
  r <- sas_run(paste(by, "proc freq data=b; tables x; by g; run;"))
  head <- c("", "", "", "Page Title", "", "Third Line", "")
  freq <- function(g, v) {
    c(
      head,
      paste0("g=", g),
      "",
      "The FREQ Procedure",
      "",
      "                              Cumulative    Cumulative",
      "x    Frequency     Percent     Frequency      Percent",
      "------------------------------------------------------",
      paste0(v[1], "           1       50.00             1        50.00"),
      paste0(v[2], "           1       50.00             2       100.00")
    )
  }
  expect_identical(sub(" +$", "", r$listing), c(freq(1, 2:3), freq(2, 3:4)))
  # PROC COMPARE: the global block and each BY group are pages; the value
  # comparison follows three blank lines on the same page
  r <- sas_run(paste(by, "proc compare base=b compare=c; by g; id id; run;"))
  l <- sub(" +$", "", r$listing)
  at <- which(l == "The COMPARE Procedure")
  expect_length(at, 3L)
  for (k in at) {
    expect_identical(l[k - 7:1], head)
  }
  v <- which(l == "Value Comparison Results for Variables")
  expect_length(v, 2L)
  for (k in v) {
    expect_identical(l[k - 4:1], c("x         NUM     8     1    1.000", "", "", ""))
  }
  # the same pages under FORMDLIM='': a form feed starts each page after the first
  r <- sas_run(paste(
    sub("formdlim=' '", "formdlim=''", by),
    "proc freq data=b; tables x; by g; run;"
  ))
  expect_identical(r$listing[c(1, 5)], c("Page Title", "g=1"))
  expect_identical(r$listing[startsWith(r$listing, "\f")], "\fPage Title")
})

test_that("a title-only page is never written (TITLE above BY groups under FORMDLIM='')", {
  r <- sas_run(paste(
    "data b; do g = 1 to 2; x = g; output; end; run;",
    "title 'T'; proc print data=b; by g; run;"
  ))
  expect_identical(r$listing[1:3], c("T", "", "g=1"))
  expect_false(any(startsWith(r$listing, "\f")))
})

test_that("a listing line that starts with a form feed fails loud", {
  expect_error(
    sas_run("data a; c = '0C'x || 'x'; run; proc print data=a noobs; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("the pages of a session continue over its submissions", {
  s <- sas_session()
  on.exit(sas_session_close(s))
  sas_run(pages_prog, session = s)
  r <- sas_run("proc print data=a; run;", session = s)
  # the first page of the second submission is not the first of the listing
  expect_identical(r$listing[1], "\fObs    x")
  lst <- sas_ods_listing(s)
  expect_false(any(grepl("\f", lst, fixed = TRUE)))
  expect_identical(sum(lst == "Obs    x"), 2L)
})

test_that("a procedure result holds the lines of its listing file and the console form", {
  d <- data.frame(g = c(1, 1, 2), x = c(1, 2, 3))
  res <- sas_proc_univariate(d, var = x, .settings = sas_settings(titles = "U"))
  expect_identical(res$listing[1:3], c("U", "", "The UNIVARIATE Procedure"))
  res <- d |>
    sas_proc_freq(tables = sas_freq_tables("x"), by = g)
  expect_identical(sum(startsWith(res$listing, "\f")), 1L)
  con <- sas_ods_listing(res)
  expect_false(any(grepl("\f", con, fixed = TRUE)))
  expect_identical(con[1], "g=1")
  res <- d |>
    sas_proc_freq(tables = sas_freq_tables("x"), by = g, .settings = sas_settings(formdlim = " "))
  expect_identical(res$listing[1:3], c(" ", strrep(" ", 132), " "))
  expect_identical(sas_ods_listing(res)[1], "g=1")
})

test_that("the console shows a blank line between pages", {
  r <- sas_run(paste(fdl_blank, pages_prog))
  withr::local_options(sasonr.print = "listing")
  out <- utils::capture.output(print(r))
  expect_identical(out[1], "Obs    x")
  at <- which(out == "The MEANS Procedure")
  expect_identical(out[at - 2:1], c(" 2     2", ""))
  expect_false(any(grepl("\f", out, fixed = TRUE)))
})
