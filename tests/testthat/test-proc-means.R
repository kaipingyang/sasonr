# These tests check the PROC MEANS computations and layouts.  Strict mode
# stays on; the tests that request statistics which are `approximate` or not
# supported in the PROC statistics registry (SKEWNESS, quantile layouts ...) run
# them through run_approx(): strict off for that one program, only its
# `sasonr_strict_warning` warnings muffled (the gate itself is tested in
# test-stats-exact.R).
run_approx <- function(code, ...) {
  withr::with_options(
    list(sasonr.strict = FALSE),
    withCallingHandlers(
      sas_run(code, ...),
      sasonr_strict_warning = function(w) invokeRestart("muffleWarning")
    )
  )
}

squish <- function(x) {
  x <- gsub("[[:space:]]+", " ", trimws(x))
  x[nzchar(x)]
}

means_data <- "
data d; input g $ h $ x w f; datalines;
A P 10 1 2
A Q 20 2 1
B P 30 3 1
B . 40 4 3
. P 50 1 1
;
run;
"

test_that("default statistics and the listing of one analysis variable", {
  res <- sas_run(paste(means_data, "proc means data=d; var x; run;"))
  # a single-digit count prints in a one-column N field
  expect_equal(
    squish(res$listing),
    c(
      "The MEANS Procedure",
      "Analysis Variable : x",
      "N Mean Std Dev Minimum Maximum",
      strrep("-", 65),
      "5 30.0000000 15.8113883 10.0000000 50.0000000",
      strrep("-", 65)
    )
  )
  # a 2-column N field comes from BY groups (13 observations: see
  # test-proc-misc.R)
})

test_that("OUTPUT OUT= with CLASS: _TYPE_ numbering, _FREQ_, missing class values excluded", {
  res <- sas_run(paste(
    means_data,
    "proc means data=d noprint; class g h; var x;
    output out=o mean=m n=cnt; run;"
  ))
  o <- res$work$o
  expect_equal(names(o), c("g", "h", "_TYPE_", "_FREQ_", "m", "cnt"))
  expect_equal(o$`_TYPE_`, c(0, 1, 1, 2, 2, 3, 3, 3))
  expect_equal(o$`_FREQ_`, c(3, 2, 1, 2, 1, 1, 1, 1))
  expect_equal(o$m, c(20, 20, 20, 15, 30, 10, 20, 30))
  expect_equal(o$g, c("", "", "", "A", "B", "A", "A", "B"))
  expect_equal(descriptor_value(res$meta$o, "disp", "_type_"), "_TYPE_")
})

test_that("CLASS / MISSING, NWAY, TYPES and WAYS select the combinations", {
  res <- sas_run(paste(
    means_data,
    "proc means data=d noprint nway; class g / missing; var x;
    output out=o sum=s; run;
    proc means data=d noprint; class g h; types g h*g; var x; output out=t n=n; run;
    proc means data=d noprint; class g h; ways 1; var x; output out=w n=n; run;"
  ))
  expect_equal(res$work$o$g, c("", "A", "B"))
  expect_equal(res$work$o$s, c(50, 30, 70))
  expect_equal(res$work$t$`_TYPE_`, c(2, 2, 3, 3, 3))
  expect_equal(res$work$w$`_TYPE_`, c(1, 1, 2, 2))
})

test_that("FREQ and WEIGHT: weighted SUM / MEAN / VAR, frequencies count in N", {
  res <- sas_run(paste(
    means_data,
    "proc means data=d noprint; var x; freq f;
    output out=a n=n sum=s mean=m; run;
    proc means data=d noprint; var x; weight w; output out=b n=n sum=s mean=m var=v sumwgt=sw stderr=se; run;"
  ))
  expect_equal(
    unlist(res$work$a[c("_FREQ_", "n", "s", "m")]),
    c(`_FREQ_` = 8, n = 8, s = 240, m = 30)
  )
  b <- res$work$b
  expect_equal(b$s, 10 + 40 + 90 + 160 + 50)
  expect_equal(b$sw, 11)
  expect_equal(b$m, 350 / 11)
  css <- sum(c(1, 2, 3, 4, 1) * (c(10, 20, 30, 40, 50) - 350 / 11)^2)
  expect_equal(b$v, css / 4)
  expect_equal(b$se, sqrt(css / 4 / 11))
})

test_that("quantiles follow QNTLDEF (default 5) and weighted percentiles", {
  res <- run_approx(
    "data q; do x = 1 to 10; output; end; run;
    proc means data=q noprint; var x; output out=a median=md q1=q1 q3=q3 p20=p20 p90=p90; run;
    proc means data=q noprint qntldef=1; var x; output out=b q1=q1; run;
    proc means data=q noprint qntldef=4; var x; output out=c q1=q1; run;"
  )
  expect_equal(
    unlist(res$work$a[c("md", "q1", "q3", "p20", "p90")]),
    c(md = 5.5, q1 = 3, q3 = 8, p20 = 2.5, p90 = 9.5)
  )
  expect_equal(res$work$b$q1, 2.5)
  expect_equal(res$work$c$q1, 2.75)
})

test_that("default OUT= is the _STAT_ long form; AUTONAME and empty names", {
  res <- sas_run(paste(
    means_data,
    "proc means data=d noprint; var x w; output out=o; run;
    proc means data=d noprint; var x; output out=a mean= max= / autoname; run;
    proc means data=d noprint; var x w; output out=b mean=; run;"
  ))
  expect_equal(res$work$o$`_STAT_`, c("N", "MIN", "MAX", "MEAN", "STD"))
  expect_equal(names(res$work$o), c("_TYPE_", "_FREQ_", "_STAT_", "x", "w"))
  expect_equal(descriptor_value(res$meta$a, "disp", "x_mean"), "x_Mean")
  expect_equal(names(res$work$b), c("_TYPE_", "_FREQ_", "x", "w"))
})

test_that("BY groups must be sorted; ID keeps the group maximum", {
  expect_error(
    sas_run(paste(means_data, "proc means data=d noprint; by g; var x; output out=o; run;")),
    class = "sasonr_runtime_error"
  )
  res <- sas_run(
    "data d; input id g $ x; datalines;
1 A 10
2 A 20
4 B 40
;
run;
proc means data=d noprint; class g; id id; var x; output out=o mean=m; run;"
  )
  expect_equal(res$work$o$id, c(4, 2, 4))
  expect_equal(names(res$work$o), c("g", "id", "_TYPE_", "_FREQ_", "m"))
})

test_that("confidence limits, t and p values; MAXDEC in the listing", {
  res <- run_approx(
    "data d; do x = 2 to 10; output; end; run;
    proc means data=d n mean stderr clm t probt maxdec=3; var x; run;"
  )
  expect_equal(squish(res$listing)[6], "9 6.000 0.913 3.895 8.105 6.57 0.0002")
  expect_equal(squish(res$listing)[3], "Lower 95% Upper 95%")
})

test_that("PROC SUMMARY needs PRINT or OUTPUT; unsupported options fail loud", {
  d <- "data a; x = 1; run;"
  expect_error(
    sas_run(paste(d, "proc summary data=a; var x; run;")),
    class = "sasonr_runtime_error"
  )
  expect_equal(
    squish(sas_run(paste(d, "proc summary data=a print; var x; run;"))$listing)[1],
    "The SUMMARY Procedure"
  )
  expect_error(
    sas_run(paste(d, "proc means data=a completetypes; var x; run;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste(d, "proc means data=a; var x; output out=o mean=m / levels; run;")),
    class = "sasonr_unsupported"
  )
  expect_error(sas_run(paste(d, "proc means data=a; zzz x; run;")), class = "sasonr_syntax_error")
})

# Printed-table geometry: every value field is FW= columns wide whatever the
# value looks like, panels hold as many statistics as fit and the dashed rule is
# exactly the table width (24 observations, so N prints in two columns).
panel_data <- "
data p;
  length g $8;
  do i = 1 to 24;
    x = i / 7 + 0.125;
    g = 'A'; if i > 12 then g = 'B';
    output;
  end;
  drop i;
run;
"
twelve <- "n mean std stderr min max median q1 q3 sum var cv"
rules_of <- function(res) {
  l <- squish(res$listing)
  l[grepl("^-+$", l)]
}
# heading lines: everything except the dashed rules and the data rows (a value
# row starts with a digit, '.' or '-' -- or with one of the two CLASS levels)
heads_of <- function(res) {
  l <- squish(res$listing)
  l[!grepl("^[0-9.<-]", l) & !grepl("^[AB] ", l)]
}

test_that("twelve statistics print in two panels of 10 + 2 at LINESIZE=132", {
  res <- sas_run(paste(panel_data, "proc means data=p", twelve, "; var x; run;"))
  expect_equal(
    heads_of(res),
    c(
      "The MEANS Procedure",
      "Analysis Variable : x",
      "Lower Upper",
      "N Mean Std Dev Std Error Minimum Maximum Median Quartile Quartile Sum",
      "Analysis Variable : x",
      "Coeff of",
      "Variance Variation"
    )
  )
  expect_equal(rules_of(res), c(rep(strrep("-", 128), 2L), rep(strrep("-", 28), 2L)))
})

test_that("MAXDEC= does not change the table geometry", {
  res <- sas_run(paste(panel_data, "proc means data=p maxdec=0", twelve, "; var x; run;"))
  expect_equal(rules_of(res), c(rep(strrep("-", 128), 2L), rep(strrep("-", 28), 2L)))
  res4 <- sas_run(paste(panel_data, "proc means data=p maxdec=4", twelve, "; var x; run;"))
  expect_equal(rules_of(res4), rules_of(res))
})

test_that("fewer statistics use wider gaps (16 columns apart, one panel)", {
  res <- sas_run(paste(panel_data, "proc means data=p n mean std min max; var x; run;"))
  expect_equal(rules_of(res), rep(strrep("-", 66), 2L))
  res9 <- sas_run(paste(
    panel_data,
    "options linesize=200; proc means data=p",
    twelve,
    "; var x; run;"
  ))
  expect_equal(rules_of(res9), rep(strrep("-", 178), 2L))
})

test_that("LINESIZE= sets the panel width", {
  res <- sas_run(paste(
    panel_data,
    "options linesize=100; proc means data=p",
    twelve,
    "; var x; run;"
  ))
  expect_equal(rules_of(res), c(rep(strrep("-", 100), 2L), rep(strrep("-", 60), 2L)))
  expect_equal(
    heads_of(res),
    c(
      "The MEANS Procedure",
      "Analysis Variable : x",
      "Lower",
      "N Mean Std Dev Std Error Minimum Maximum Median Quartile",
      "Analysis Variable : x",
      "Upper Coeff of",
      "Quartile Sum Variance Variation"
    )
  )
})

test_that("CLASS tables repeat the fixed columns in every panel", {
  res <- sas_run(paste(panel_data, "proc means data=p", twelve, "; class g; var x; run;"))
  expect_equal(
    heads_of(res),
    c(
      "The MEANS Procedure",
      "Analysis Variable : x",
      "N Lower Upper",
      "g Obs N Mean Std Dev Std Error Minimum Maximum Median Quartile Quartile",
      "Analysis Variable : x",
      "N Coeff of",
      "g Obs Sum Variance Variation"
    )
  )
  expect_equal(rules_of(res), c(rep(strrep("-", 129), 2L), rep(strrep("-", 59), 2L)))
})

test_that("unsupported panel layouts fail loud instead of printing a wrong rule", {
  expect_error(
    sas_run(paste(panel_data, "proc means data=p fw=8 n mean std min max; var x; run;")),
    class = "sasonr_unsupported"
  )
  # a CLASS column keeps its declared length; narrowing one that does not fit is not supported
  expect_error(
    sas_run(
      "data q; length c $200; do i = 1 to 10; c = 'A'; x = i; output; end; drop i; run;
    proc means data=q n mean std stderr min max median q1 q3 sum var cv; class c; var x; run;"
    ),
    class = "sasonr_unsupported"
  )
})


test_that("default decimals of the printed table (FW=12, no MAXDEC) follow the default-decimals rule", {
  n <- means_num_text
  expect_identical(n(42, 12L, NULL), "42.0000000")
  expect_identical(n(1.5, 12L, NULL), "1.5000000")
  expect_identical(n(0, 12L, NULL), "0")
  expect_identical(n(-1000.5, 12L, NULL), "-1000.50")
  expect_identical(n(999.99999995, 12L, NULL), "1000.00")
  expect_identical(n(12345.678, 12L, NULL), "12345.68")
  expect_identical(n(99999999.9, 12L, NULL), "99999999.90")
  expect_identical(n(999999999.9, 12L, NULL), "1000000000")
  expect_identical(n(123456789012.9, 12L, NULL), "123456789013")
  expect_identical(n(-123456789012.9, 12L, NULL), "-1.234568E11")
  expect_identical(n(0.000123456, 12L, NULL), "0.000123456")
  expect_identical(n(0.0009999999999, 12L, NULL), "0.001000000")
  expect_identical(n(9.9999e-6, 12L, NULL), "9.9999E-6")
  expect_identical(n(1e-10, 12L, NULL), "1E-10")
  expect_identical(n(1.23456789e-100, 12L, NULL), "1.23457E-100")
})
test_that("MAXDEC=, FW= and QNTLDEF= require an integer constant", {
  d <- "data a; input x; datalines;\n1.234\n2.345\n;\n"
  for (opt in c("maxdec=2.5", "maxdec=abc", "fw=12.5", "fw=8.5", "qntldef=2.5", "pctldef=3.5")) {
    expect_error(
      sas_run(paste0(d, "proc means data=a ", opt, " mean; var x; run;")),
      "Expecting an integer constant",
      class = "sasonr_syntax_error"
    )
  }
  expect_error(
    sas_run(paste0(d, "proc means data=a alpha=abc clm; var x; run;")),
    "a numeric constant, a datetime constant",
    class = "sasonr_syntax_error"
  )
})

test_that("a negative MAXDEC= warns and the default formats are used", {
  withr::local_options(sasonr.step_notes = TRUE)
  d <- "data a; input x; datalines;\n1.234\n2.345\n3.456\n4.567\n;\n"
  r <- sas_run(paste0(d, "proc means data=a maxdec=-1 mean; var x; run;"))
  expect_true("WARNING: NDec value is inappropriate, BEST format will be used." %in% msgs(r))
  expect_identical(squish(r$listing)[5], "2.9005000")
})

test_that("an ALPHA= outside 0 to 1 warns and the confidence limits are missing", {
  withr::local_options(sasonr.step_notes = TRUE)
  d <- "data a; input x; datalines;\n1.234\n2.345\n3.456\n4.567\n;\n"
  for (a in c("1.5", "-0.1")) {
    r <- run_approx(paste0(d, "proc means data=a alpha=", a, " clm; var x; run;"))
    expect_true(
      paste(
        "WARNING: Invalid ALPHA value provided.  Confidence limits will be missing.",
        " Valid range: 0 < ALPHA < 1."
      ) %in%
        msgs(r)
    )
    expect_identical(
      squish(r$listing)[c(3, 4, 6)],
      c("Lower .% Upper .%", "CL for Mean CL for Mean", ". .")
    )
  }
  expect_error(
    run_approx(paste0(d, "proc means data=a alpha=1.5 noprint; var x; output out=o lclm=l; run;")),
    class = "sasonr_unsupported"
  )
})

test_that("a negative WAYS value warns and is ignored; a fractional one is truncated", {
  withr::local_options(sasonr.step_notes = TRUE)
  d <- "data a; input g $ h $ x; datalines;\na p 1\na q 2\nb p 3\nb q 4\n;\n"
  r <- sas_run(paste0(d, "proc means data=a mean; class g h; ways -1; var x; run;"))
  expect_true("WARNING: The way value -1 is out of range and will be ignored." %in% msgs(r))
  expect_identical(
    squish(sas_run(paste0(d, "proc means data=a mean; class g h; var x; run;"))$listing),
    squish(r$listing)
  )
  expect_identical(
    squish(sas_run(paste0(d, "proc means data=a mean; class g h; ways 1.5; var x; run;"))$listing),
    squish(sas_run(paste0(d, "proc means data=a mean; class g h; ways 1; var x; run;"))$listing)
  )
})

test_that("ORDER=FREQ keeps tied levels in data order", {
  d <- "data d; input g $ x @@; datalines;\nb 1 a 1 a 1 b 1 c 1\n;\n"
  res <- sas_run(paste0(
    d,
    "proc means data=d order=freq n; class g; var x; output out=o n=n; run;"
  ))
  expect_equal(res$work$o$g, c("", "b", "a", "c"))
  expect_equal(squish(res$listing)[6:8], c("b 2 2", "a 2 2", "c 1 1"))
  r2 <- sas_run(paste0(d, "proc summary data=d order=freq; class g; var x; output out=o n=n; run;"))
  expect_equal(r2$work$o$g, c("", "b", "a", "c"))
  # the tie order under DESCENDING is not established
  expect_error(
    sas_run(paste0(d, "proc means data=d n; class g / order=freq descending; var x; run;")),
    class = "sasonr_unsupported"
  )
})

test_that("ORDER=FORMATTED on numeric texts of different lengths fails loud", {
  d <- "data d; input x @@; datalines;\n10 9 100 -1\n;\n"
  expect_error(
    sas_run(paste0(d, "proc means data=d order=formatted n; class x; var x; run;")),
    class = "sasonr_unsupported"
  )
  # texts of one length sort the same with or without the alignment
  res <- sas_run(paste0(
    "data d; input x @@; datalines;\n3 1 2\n;\n",
    "proc means data=d order=formatted noprint; class x; var x; output out=o n=n; run;"
  ))
  expect_equal(res$work$o$x, c(NA, 1, 2, 3))
})

test_that("character class values that differ in leading blanks print as two rows", {
  res <- sas_run(
    "data d; input g $char3. x; datalines;\n a 1\na  2\na  3\n a 4\n;\nproc means data=d n sum; class g; var x; run;"
  )
  l <- res$listing[nzchar(trimws(res$listing))]
  rows <- l[startsWith(trimws(l), "a")]
  expect_equal(substr(rows, 1, 10), c(" a       2", "a        2"))
})

test_that("with MAXDEC= a missing statistic sits in the decimal point column", {
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data m; input g $ x; datalines;",
    "A 1.5",
    "A 2.25",
    "B 3",
    "; run;",
    "proc means data=m n mean std maxdec=3; class g; var x; run;"
  )
  l <- sas_run(code)$listing
  expect_true(any(l == "B             1    1           3.000            ."))
})

test_that("with MAXDEC=2 missing STDERR, T and PRT sit in their decimal point columns", {
  withr::local_options(sasonr.strict = FALSE)
  code <- paste(
    sep = "\n",
    "options nocenter;",
    "data m; input g $ x; datalines;",
    "A 1.5",
    "A 2.25",
    "B 3",
    "; run;",
    "proc means data=m n mean stderr t prt maxdec=2; class g; var x; run;"
  )
  l <- suppressWarnings(sas_run(code))$listing
  expect_true(any(l == "B             1    1            3.00             .          .         ."))
  # T and PRT under another MAXDEC= are not placed
  code3 <- sub("maxdec=2", "maxdec=3", code)
  expect_error(suppressWarnings(sas_run(code3)), class = "sasonr_unsupported")
})
