test_that("the comparison kernel compares two data frames at the data level", {
  a <- data.frame(id = 1:3, x = c(1, 2, 3), y = c("a", "b", "c"), stringsAsFactors = FALSE)
  b <- a
  b$x[2] <- 9
  r <- compare_kernel(a, b, id = "id")
  expect_identical(r$total_unequal, 1L)
  expect_identical(r$nunequal_vars, 1L)
  expect_identical(r$n_common, 3L)
  expect_identical(r$sysinfo, 4096L)
  expect_identical(r$pairs$base, c("x", "y"))
})

test_that("the comparison kernel matches observations by position without ID", {
  a <- data.frame(x = c(1, 2, 3))
  b <- data.frame(x = c(1, 5, 3))
  r <- compare_kernel(a, b)
  expect_false(r$id_mode)
  expect_identical(r$total_unequal, 1L)
})

test_that("the comparison kernel separates the special missing values", {
  a <- data.frame(x = c(1, NA_real_))
  b <- data.frame(x = c(1, sas_na(".A")))
  r <- compare_kernel(a, b)
  expect_identical(r$total_unequal, 1L)
  # two plain missing values are equal
  expect_identical(
    compare_kernel(data.frame(x = NA_real_), data.frame(x = NA_real_))$total_unequal,
    0L
  )
})

test_that("the comparison kernel applies METHOD and CRITERION", {
  a <- data.frame(x = c(10, 100))
  b <- data.frame(x = c(10.0001, 100.05))
  expect_identical(compare_kernel(a, b)$total_unequal, 2L)
  expect_identical(compare_kernel(a, b, method = "absolute", criterion = 1e-4)$total_unequal, 1L)
  expect_identical(compare_kernel(a, b, method = "relative", criterion = 0.001)$total_unequal, 0L)
  expect_identical(compare_kernel(a, b, method = "percent", criterion = 0.1)$total_unequal, 0L)
})

test_that("PROC COMPARE runs and reports through the step verb", {
  code <- paste(
    "data base; input id a b; datalines;",
    "1 10 100",
    "2 20 200",
    "3 30 300",
    ";",
    "run;",
    "data comp; set base; if id=2 then b=205; run;",
    "proc compare base=base compare=comp; run;",
    sep = "\n"
  )
  r <- sas_run(code)
  expect_true(any(grepl("The COMPARE Procedure", r$listing, fixed = TRUE)))
  expect_true(any(grepl(
    "Total Number of Values which Compare Unequal: 1.",
    r$listing,
    fixed = TRUE
  )))
  expect_false(any(grepl("No unequal values were found", r$listing, fixed = TRUE)))
})

test_that("PROC COMPARE prints the equal-case NOTE and sets SYSINFO", {
  code <- paste(
    "data base; input id a; datalines;",
    "1 10",
    "2 20",
    ";",
    "run;",
    "proc compare base=base compare=base; run;",
    "%put SYSINFO=&sysinfo;",
    sep = "\n"
  )
  r <- sas_run(code)
  expect_true(any(grepl("No unequal values were found", r$listing, fixed = TRUE)))
  expect_true(any(grepl("SYSINFO=0", r$log, fixed = TRUE)))
})

test_that("PROC COMPARE writes the OUT= data set", {
  code <- paste(
    "data base; input id a; datalines;",
    "1 10",
    "2 20",
    "3 30",
    ";",
    "run;",
    "data comp; set base; if id=2 then a=25; run;",
    "proc compare base=base compare=comp out=d; run;",
    sep = "\n"
  )
  s <- sas_session(
    work = list(
      base = data.frame(id = 1:3, a = c(10, 20, 30)),
      comp = data.frame(id = 1:3, a = c(10, 25, 30))
    )
  )
  s |> sas_proc_step(sas_proc_compare(base = "base", compare = "comp", out = "d"))
  d <- sas_work(s)$d
  expect_identical(names(d), c("_TYPE_", "_OBS_", "id", "a"))
  expect_identical(nrow(d), 3L)
  expect_identical(d$a, c(0, 5, 0))
})

test_that("the step form takes the R arguments of PROC COMPARE", {
  s <- sas_session(
    work = list(
      base = data.frame(id = 1:2, a = c(1, 2)),
      comp = data.frame(id = 1:2, a = c(1, 9))
    )
  )
  s |> sas_proc_step(sas_proc_compare(base = "base", compare = "comp", id = id))
  expect_true(any(grepl(
    "Total Number of Values which Compare Unequal: 1.",
    sas_ods_listing(s),
    fixed = TRUE
  )))
})

test_that("OUTSTATS= fails loud under strict mode because PROBT is approximate", {
  code <- paste(
    "data b; input id a; datalines;",
    "1 1",
    "2 2",
    "3 3",
    ";",
    "run;",
    "proc compare base=b compare=b outstats=os; run;",
    sep = "\n"
  )
  old <- options(sasonr.strict = TRUE)
  on.exit(options(old), add = TRUE)
  expect_error(sas_run(code), class = "sasonr_unsupported")
})

test_that("OUTSTATS= computes with strict mode off and notes the approximate function", {
  code <- paste(
    "data b; input id a; datalines;",
    "1 1",
    "2 2",
    "3 3",
    ";",
    "run;",
    "proc compare base=b compare=b outstats=os; run;",
    sep = "\n"
  )
  old <- options(sasonr.strict = FALSE)
  on.exit(options(old), add = TRUE)
  r <- sas_run(code)
  expect_true(any(grepl("approximate", r$log, ignore.case = TRUE)))
})

test_that("PROC COMPARE fails loud on what is not implemented", {
  one <- function(...) {
    a <- data.frame(id = 1:2, x = c(1, 2))
    b <- data.frame(id = 1:2, x = c(1, 9))
    compare_kernel(a, b, ...)
  }
  # BY with an output data set is implemented: every group's rows are written,
  # in group order, and the BY variable comes before the ID variables
  r <- sas_run(paste(
    "data a; input g $ x; datalines;",
    "a 1",
    "b 2",
    ";",
    "run;",
    "proc compare base=a compare=a out=o; by g; run;",
    sep = "\n"
  ))
  expect_identical(names(r$work$o), c("_TYPE_", "_OBS_", "g", "x"))
  expect_identical(nrow(r$work$o), 2L)
  # a duplicate ID warns and the first observation takes part
  d <- data.frame(id = c(1, 1), x = c(1, 2))
  dup <- compare_kernel(d, d, id = "id")
  expect_true(length(dup$dup_base) > 0L)
  expect_identical(dup$total_unequal, 0L)
  # a variable present on one side only
  a <- data.frame(id = 1:2, x = 1:2)
  b <- data.frame(id = 1:2, y = 1:2)
  expect_error(compare_kernel(a, b, var = c("x", "y")), class = "sasonr_unsupported")
  # a character/numeric clash: counted and listed, not compared
  c1 <- data.frame(id = 1:2, x = c("5", "6"))
  c2 <- data.frame(id = 1:2, x = c(5, 6))
  cl <- compare_kernel(c1, c2, id = "id")
  expect_identical(cl$conflicting, "x")
  expect_identical(nrow(cl$pairs), 0L)
  # PERCENT against a zero base: equal values are equal
  z1 <- data.frame(id = 1:2, x = c(0, 1))
  z2 <- data.frame(id = 1:2, x = c(0, 2))
  expect_identical(compare_kernel(z1, z2, method = "percent")$total_unequal, 1L)
})

test_that("MAXPRINT= limits the printed values and says so", {
  code <- paste(
    "data b; do i=1 to 20; a=i; output; end; run;",
    "data c; set b; if i in (5,10,15) then a=a+100; run;",
    "proc compare base=b compare=c maxprint=2 nosummary; run;",
    sep = "\n"
  )
  r <- sas_run(code)
  expect_true(any(grepl("MAXPRINT=(2,2) printing limit has been reached", r$listing, fixed = TRUE)))
  # LISTALL is implemented: it lists the variables that are only in one data set
  code2 <- paste(
    "data b; input id a b; datalines;",
    "1 10 100",
    "2 20 200",
    ";",
    "run;",
    "data c; input id a; datalines;",
    "1 10",
    "2 20",
    ";",
    "run;",
    "proc compare base=b compare=c listall; run;",
    sep = "\n"
  )
  r2 <- sas_run(code2)
  expect_true(any(grepl("Listing of Variables in WORK.B", r2$listing, fixed = TRUE)))
  # a documented option this does not implement still fails loud
  code3 <- paste(
    "data a; input x; datalines;",
    "1",
    "2",
    ";",
    "run;",
    "proc compare base=a compare=a allstats; run;",
    sep = "\n"
  )
  expect_error(sas_run(code3), class = "sasonr_unsupported")
})

test_that("PROC COMPARE turns a factor into its labels", {
  a <- data.frame(id = 1:2, f = factor(c("a", "b")))
  b <- data.frame(id = 1:2, f = factor(c("a", "c"), levels = c("a", "b", "c")))
  out <- compare_kernel(a, b, id = "id", var = "f")
  expect_identical(out$total_unequal, 1L)
})

test_that("the Data Set Summary prints a real date-time", {
  code <- paste(
    "data a; input x; datalines;",
    "1",
    "2",
    ";",
    "run;",
    "proc compare base=a compare=a; run;",
    sep = "\n"
  )
  r <- sas_run(code)
  sm <- grep("^WORK\\.A", r$listing, value = TRUE)
  expect_true(length(sm) > 0L)
  expect_false(any(grepl("<datetime>", sm, fixed = TRUE)))
  expect_true(any(grepl("[0-9]{2}[A-Z]{3}[0-9]{2}:[0-9]{2}:[0-9]{2}", sm)))
})

compare_tiny <- function(proc) {
  paste(
    "data b; input id x; datalines;",
    "1 1.0000001",
    "2 2.5",
    ";",
    "run;",
    "data c; input id x; datalines;",
    "1 1.0000002",
    "2 2.500000000001",
    ";",
    "run;",
    proc,
    sep = "\n"
  )
}

test_that("small differences are written with the D format of each column", {
  r <- sas_run(compare_tiny("proc compare base=b compare=c; id id; run;"))
  lst <- r$listing
  expect_true("Maximum Difference: 0.0000001." %in% lst)
  # MaxDif: D7.2.; the value table: D9.3.
  expect_true("x         NUM     8     2     1E-7" %in% lst)
  expect_true("       1  ||     1.0000     1.0000       1E-7       1E-5" %in% lst)
  expect_true("       2  ||     2.5000     2.5000      1E-12      4E-11" %in% lst)
  # with an ID statement the row shows the ID value
  r2 <- sas_run(paste(
    "data b; input id x; datalines;",
    "5 1",
    "7 2",
    ";",
    "run;",
    "data c; input id x; datalines;",
    "5 1",
    "7 3",
    ";",
    "run;",
    "proc compare base=b compare=c; id id; run;",
    sep = "\n"
  ))
  expect_true("       7  ||     2.0000     3.0000     1.0000    50.0000" %in% r2$listing)
})

test_that("the column formats follow D7.2. and D9.3.", {
  expect_identical(
    trimws(vapply(c(1, 10, 88, 200, 0.05, 0), maxdif_text, "")),
    c("1.000", "10.000", "88.000", "200", "0.050", "0")
  )
  expect_identical(
    trimws(vapply(
      c(1000, 666.6666667, 0.0011, 0.000100000000000001, 2.5),
      function(x) compare_d(x, 9L, 3L),
      ""
    )),
    c("1000", "666.6667", "0.001100", "0.000100", "2.5000")
  )
  # an E form of D7.2. with more than one mantissa place fails loud
  expect_error(maxdif_text(1.234567e-7), class = "sasonr_unsupported")
  # the Maximum Difference line: one text for every precision it may use
  expect_identical(
    vapply(c(0, 5, 360, 0.04999999999999716, 1.0000002 - 1.0000001), dif_text, ""),
    c("0", "5", "360", "0.05", "0.0000001")
  )
  expect_error(dif_text(1 / 3), class = "sasonr_unsupported")
})

test_that("a comparison inside the criterion ends with the Maximum Difference line", {
  r <- sas_run(compare_tiny(
    "proc compare base=b compare=c criterion=0.01 method=absolute; id id; run;"
  ))
  lst <- r$listing[nzchar(trimws(r$listing))]
  expect_identical(tail(lst, 1L), "Maximum Difference: 0.0000001.")
  expect_false(any(grepl("Value Comparison Results", lst, fixed = TRUE)))
})

test_that("the Observation Summary prints a Match line only when it is not the first or last observation", {
  # a duplicate ID inside BASE=: the last pair is also the last observation
  r <- sas_run(paste(
    "data base; input id a; datalines;",
    "1 10",
    "1 20",
    "2 30",
    ";",
    "run;",
    "data comp; input id a; datalines;",
    "1 10",
    "2 30",
    ";",
    "run;",
    "proc compare base=base compare=comp; id id; run;",
    sep = "\n"
  ))
  expect_true("Last  Obs           3        2  id=2" %in% r$listing)
  expect_false(any(grepl("Match", r$listing, fixed = TRUE)))
  expect_true("Number of Duplicate Observations found in WORK.BASE: 1." %in% r$listing)
  # an observation only in COMPARE= after the last pair
  r2 <- sas_run(paste(
    "data base; input id a; datalines;",
    "1 10",
    "2 20",
    "3 30",
    ";",
    "run;",
    "data comp; input id a; datalines;",
    "1 10",
    "3 30",
    "4 40",
    ";",
    "run;",
    "proc compare base=base compare=comp; id id; run;",
    sep = "\n"
  ))
  expect_true(all(
    c(
      "First Obs           1        1  id=1",
      "Last  Match         3        2  id=3",
      "Last  Obs           .        3  id=4"
    ) %in%
      r2$listing
  ))
  # an observation only in COMPARE= before the first pair
  r3 <- sas_run(paste(
    "data base; input id a; datalines;",
    "2 20",
    "3 30",
    ";",
    "run;",
    "data comp; input id a; datalines;",
    "1 10",
    "2 20",
    "3 30",
    ";",
    "run;",
    "proc compare base=base compare=comp; id id; run;",
    sep = "\n"
  ))
  expect_true(all(
    c(
      "First Obs           .        1  id=1",
      "First Match         1        2  id=2",
      "Last  Obs           2        3  id=3"
    ) %in%
      r3$listing
  ))
})

test_that("Observation Summary configurations that are not implemented fail loud", {
  run <- function(b, c) {
    sas_run(paste(
      "data base; input id a; datalines;",
      b,
      ";",
      "run;",
      "data comp; input id a; datalines;",
      c,
      ";",
      "run;",
      "proc compare base=base compare=comp; id id; run;",
      sep = "\n"
    ))
  }
  # a duplicate ID as the last observation
  expect_error(run("1 10\n2 20\n2 30", "1 10\n2 20"), class = "sasonr_unsupported")
  # a duplicate ID in COMPARE=
  expect_error(run("1 10\n2 20", "1 10\n1 11\n2 20"), class = "sasonr_unsupported")
  # Match lines together with Unequal lines
  expect_error(run("1 10\n2 20\n3 30", "1 10\n2 25"), class = "sasonr_unsupported")
  # a COMPARE value below the BASE value prints with its sign
  r <- run("1 10\n2 20", "1 10\n2 15")
  expect_true(any(grepl("-5.0000", r$listing, fixed = TRUE)))
})

test_that("the OUTSTATS= data set labels its columns", {
  expect_identical(compare_out_label("_BASE_", "STAT"), "Statistic for Base Values")
  expect_identical(compare_out_label("_TYPE_", "STAT"), "Name of Statistic")
  expect_identical(compare_out_label("_TYPE_", "COMP"), "Type of Observation")
  st <- compare_out_store(
    tibble::tibble(
      `_VAR_` = "x",
      `_TYPE_` = "N",
      `_BASE_` = 1,
      `_COMP_` = 1,
      `_DIF_` = 1,
      `_PCTDIF_` = 1
    ),
    "STAT"
  )
  expect_identical(
    st$meta@labels[[match("_pctdif_", st$meta@names)]],
    "Statistic for Percent Difference Values"
  )
  expect_identical(st$meta@lengths[[match("_var_", st$meta@names)]], 1L)
  # WORK names are lower case, the display case is in the metadata
  expect_identical(names(st$data), c("_var_", "_type_", "_base_", "_comp_", "_dif_", "_pctdif_"))
  expect_identical(
    st$meta@disp,
    c("_VAR_", "_TYPE_", "_BASE_", "_COMP_", "_DIF_", "_PCTDIF_")
  )
})

test_that("PROC PRINT fails loud on a value too small for the decimals of its column", {
  expect_error(
    sas_run(paste(
      "data a; x = 1e-7; output; x = 1e-12; output; run;",
      "proc print data=a; run;",
      sep = "\n"
    )),
    class = "sasonr_unsupported"
  )
  # decimals held at 2 by a wide integer part: the small value is 0.00
  r <- sas_run(paste(
    "data a; v = 0.000123; output; v = 123456789012; output; run;",
    "proc print data=a; run;",
    sep = "\n"
  ))
  expect_true(any(grepl("^ *1 +0\\.00$", r$listing)))
})

test_that("WORK variable names must be lower case with the display case in the metadata", {
  m <- new_descriptor(
    names = c("_type_", "id"),
    disp = c("_TYPE_", "Id"),
    types = c("num", "num"),
    lengths = c(8L, 8L),
    formats = list(NULL, NULL),
    informats = list(NULL, NULL),
    labels = list(NULL, NULL)
  )
  expect_identical(
    work_disp_names(c("_type_", "id"), m, "d"),
    c("_TYPE_", "Id")
  )
  expect_error(
    work_disp_names("_TYPE_", m, "d"),
    class = "sasonr_internal_error"
  )
})

test_that("more differences than the default MAXPRINT limits fail loud", {
  work <- list(
    a = tibble::tibble(id = as.numeric(1:60), x = as.numeric(1:60)),
    b = tibble::tibble(id = as.numeric(1:60), x = as.numeric(1:60) + 1)
  )
  expect_error(
    sas_run(
      "proc compare base=a compare=b; id id; run;",
      work = work,
      on_error = "abort"
    ),
    class = "sasonr_unsupported"
  )
  # within the limits the values are printed
  work$b$x[11:60] <- work$a$x[11:60]
  r <- sas_run("proc compare base=a compare=b; id id; run;", work = work)
  expect_true(any(grepl("Base Value|Base", r$listing)))
})

test_that("the kernel keeps every difference in one table, by variable then observation", {
  a <- data.frame(
    id = 1:5,
    x = c(1, NA, 3, 0, sas_na(".A")),
    s = c("a", "b ", NA, "", "e"),
    stringsAsFactors = FALSE
  )
  b <- data.frame(
    id = 1:5,
    x = c(2, NA, 3, 4, sas_na(".B")),
    s = c("z", "b", NA, "q", "e  "),
    stringsAsFactors = FALSE
  )
  r <- compare_kernel(a, b, id = "id")
  d <- r$diffs
  expect_identical(d$var, c(1L, 1L, 1L, 2L, 2L))
  expect_identical(d$obs, c(1L, 4L, 5L, 1L, 4L))
  expect_identical(d$nb[1:2], c(1, 0))
  expect_identical(d$cc[4:5], c("z", "q"))
  expect_identical(r$ndiff, c(3L, 2L))
  expect_identical(r$missdiff, c(1L, 1L))
  expect_identical(r$maxdiff, c(4, 0))
  expect_identical(r$unequal, c(TRUE, FALSE, FALSE, TRUE, TRUE))
  # a criterion counts the values not exactly equal and the largest ratio
  p <- compare_kernel(a, b, id = "id", var = "x", method = "percent", criterion = 50)
  expect_identical(p$total_exact, 3L)
  expect_identical(p$max_criterion, 100)
  expect_identical(p$total_unequal, 3L)
})

test_that("the OUT= character mask compares character by character", {
  expect_identical(
    compare_char_mask(c("apple   ", "ab"), c("apricot ", "ab"), c(8L, 2L)),
    c("..XXXXX.", "..")
  )
  expect_identical(compare_char_mask("", "", 0L), "")
})

test_that("a ._ value in the value table fails loud", {
  code <- "data b; x = 1; run;\ndata c; x = ._; run;\nproc compare base=b compare=c; run;"
  expect_error(sas_run(code), class = "sasonr_unsupported")
})

test_that("the comparison kernel is linear in the number of observations", {
  skip_if_not_perf()
  mk <- function(n) {
    set.seed(1)
    d <- data.frame(id = seq_len(n))
    for (j in 1:10) {
      d[[paste0("x", j)]] <- round(stats::rnorm(n), 1)
    }
    d$s <- sample(c("a", "b", "c"), n, TRUE)
    e <- d
    k <- sample.int(n, n %/% 10)
    e$x1[k] <- e$x1[k] + 1
    e$s[k] <- "z"
    list(d, e)
  }
  t_of <- function(n) {
    x <- mk(n)
    system.time(
      for (i in 1:3) {
        compare_kernel(x[[1]], x[[2]], id = "id")
      }
    )[["elapsed"]]
  }
  t_of(1000)
  expect_lt(t_of(40000) / max(t_of(5000), 0.01), 16)
})

test_that("MAXPRINT= and the default limits apply under BY and fail loud when reached", {
  prog <- function(opt, n) {
    paste(
      "data b; do g=1 to 2; do i=1 to 4; a=i; output; end; end; run;",
      sprintf("data c; set b; if g = 1 and i <= %d then a=a+100; run;", n),
      sprintf("proc compare base=b compare=c %s; by g; run;", opt),
      sep = "\n"
    )
  }
  # limits not reached: the listing is printed in each group
  r <- sas_run(prog("maxprint=5", 2))
  expect_true(any(grepl("Value Comparison Results", r$listing, fixed = TRUE)))
  # a limit reached (3 differences of A in group 1)
  expect_error(sas_run(prog("maxprint=2", 3)), class = "sasonr_unsupported")
  # default limits (50 / 500) are not reached with 2 differences
  expect_true(any(grepl("Value Comparison Results", sas_run(prog("", 1))$listing, fixed = TRUE)))
})
