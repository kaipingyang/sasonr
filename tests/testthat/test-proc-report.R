report_run <- function(code) {
  withr::local_options(sasonr.center = FALSE)
  sas_run(paste("options nocenter ls=132;", code))
}

report_lines <- function(r) {
  x <- unlist(strsplit(r$listing, "\n", fixed = TRUE))
  x[nzchar(trimws(x))]
}

report_spec_fixture <- function(opts = "summarize", headline = FALSE) {
  list(
    line = 1L,
    items = list(
      list(
        var = "g",
        alias = "g",
        char = TRUE,
        usage = "order",
        fmt = NULL,
        width = 8L,
        heading = "g",
        just = "l",
        spacing = 2L,
        order = "formatted",
        descending = FALSE,
        missing = FALSE,
        noprint = FALSE,
        line = 1L
      ),
      list(
        var = "x",
        alias = "x",
        char = FALSE,
        usage = "analysis",
        stat = "sum",
        fmt = NULL,
        width = 9L,
        heading = "x",
        just = "r",
        spacing = 2L,
        order = "formatted",
        descending = FALSE,
        missing = FALSE,
        noprint = FALSE,
        line = 1L
      )
    ),
    detail = TRUE,
    breaks = list(list(stmt = "break", where = "after", var = "g", pos = 1L, opts = opts)),
    headline = headline,
    headskip = FALSE,
    noheader = FALSE,
    split = "/",
    center = FALSE
  )
}

report_data <- "data have; input region $ amount; datalines;
West 300
East 100
East 200
West 50
;
run;"

test_that("a GROUP item consolidates and sums the numeric items", {
  r <- report_run(paste(
    report_data,
    "proc report data=have nowd; column region amount; define region / group; run;"
  ))
  expect_identical(
    report_lines(r),
    c("  region       amount", "  East            300", "  West            350")
  )
})

test_that("a DISPLAY item gives a detail report, an ORDER value prints once per run", {
  r <- report_run(paste(
    report_data,
    "proc report data=have nowd; column region amount;",
    "define region / order; define amount / display; run;"
  ))
  expect_identical(
    report_lines(r),
    c(
      "  region       amount",
      "  East            100",
      "                  200",
      "  West            300",
      "                   50"
    )
  )
})

test_that("BREAK AFTER with OL and SUMMARIZE, RBREAK AFTER", {
  r <- report_run(paste(
    report_data,
    "proc report data=have nowd; column region amount; define region / order;",
    "define amount / analysis sum; break after region / ol summarize;",
    "rbreak after / summarize; run;"
  ))
  expect_identical(
    report_lines(r),
    c(
      "  region       amount",
      "  East            100",
      "                  200",
      "  --------  ---------",
      "  East            300",
      "  West            300",
      "                   50",
      "  --------  ---------",
      "  West            350",
      "                  650"
    )
  )
})

test_that("ORDER=FORMATTED orders an unformatted number by its BEST12. text", {
  it <- list(char = FALSE, fmt = NULL, order = "formatted", descending = FALSE, line = 1L)
  x <- c(9, 10, 100, -1, 1e10)
  rk <- sasonr:::report_item_rank(x, as.character(x), it)
  expect_identical(x[order(rk)], c(9, -1, 10, 100, 1e10))
  it$order <- "internal"
  rk <- sasonr:::report_item_rank(x, as.character(x), it)
  expect_identical(x[order(rk)], c(-1, 9, 10, 100, 1e10))
})

test_that("headings break at SPLIT= and at the column width", {
  expect_identical(
    sasonr:::report_heading_lines("Long heading here", 3L, "/", 1L),
    c("Lon", "g", "hea", "din", "g", "her", "e")
  )
  expect_identical(sasonr:::report_heading_lines("Long/Heading", 9L, "/", 1L), c("Long", "Heading"))
  expect_error(
    sasonr:::report_heading_lines("a b c", 3L, "/", 1L),
    class = "sasonr_unsupported"
  )
})

test_that("multi-line headings stack per column, bottom-aligned", {
  data <- "data a; length g $8 c1 c2 $12; input g $ c1 $ c2 $ n; datalines;
A x y 1.5
B xx yy 12
;
run;"
  r <- report_run(paste(
    data,
    "proc report data=a nowd split='|';
       column g c1 c2 n;
       define g / display 'Group|Name';
       define c1 / display 'One|(N=5)' width=10;
       define c2 / display 'Two|Low|(N=6)' width=10;
       define n / display 'Value';
     run;"
  ))
  expect_identical(
    report_lines(r),
    c(
      "                        Two",
      "  Group     One         Low",
      "  Name      (N=5)       (N=6)           Value",
      "  A         x           y                 1.5",
      "  B         xx          yy                 12"
    )
  )
  r <- report_run(paste(
    data,
    "proc report data=a nowd;
       column g n;
       define g / display 'Group/Name';
       define n / display 'Val/ue';
     run;"
  ))
  expect_identical(
    report_lines(r)[1:2],
    c("  Group           Val", "  Name             ue")
  )
})

test_that("the layout is a valid render model with listing-only rule rows", {
  df <- data.frame(g = c("b", "a", "b"), x = c(1, 2, 3))
  st <- sas_settings(linesize = 132L, center = FALSE)
  res <- sasonr:::report_compute(df, report_spec_fixture(c("ul", "summarize"), TRUE), st)
  m <- sasonr:::layout_report(res$tables[[1]], "listing")
  expect_silent(sasonr:::validate_sasonr_render_table(m))
  expect_identical(m$cols$space, c(2L, 2L))
  # HEADLINE and one UL rule per group
  expect_identical(sum(m$rows$listing_only), 3L)
  expect_identical(
    as.character(sasonr:::report_listing_render(m, 132L, Inf)),
    c(
      "  g                 x",
      "  -------------------",
      "  a                 2",
      "  a                 2",
      "  --------  ---------",
      "  b                 1",
      "                    3",
      "  b                 4",
      "  --------  ---------"
    )
  )
})

report_miss_data <- "data a; input o v $; datalines;
2 b
. m1
-1 n
.A sa
._ su
1 a
;
run;"

test_that("MISSING keeps numeric ORDER rows; ORDER=FORMATTED sorts the BEST12. text", {
  r <- report_run(paste(
    report_miss_data,
    "proc report data=a nowd missing; column o v; define o / order; define v / display; run;"
  ))
  expect_equal(
    trimws(report_lines(r)[-1]),
    c(".  m1", "1  a", "2  b", "A  sa", "_  su", "-1  n")
  )
})

test_that("ORDER=INTERNAL puts ._ . .A before the numbers; no MISSING drops them", {
  r <- report_run(paste(
    report_miss_data,
    "proc report data=a nowd missing; column o v; define o / order order=internal;",
    "define v / display; run;"
  ))
  expect_equal(
    trimws(report_lines(r)[-1]),
    c("_  su", ".  m1", "A  sa", "-1  n", "1  a", "2  b")
  )
  r <- report_run(paste(
    report_miss_data,
    "proc report data=a nowd; column o v; define o / order; define v / display; run;"
  ))
  expect_equal(trimws(report_lines(r)[-1]), c("1  a", "2  b", "-1  n"))
})

test_that("OPTIONS MISSING= writes the ordinary missing value; w.d keeps its column", {
  r <- report_run(paste(
    "options missing='*';",
    "data a; input k y; datalines;\n1 .\n2 2\n3 .A\n;\nrun;",
    "proc report data=a nowd; column k y; define k / display; define y / display format=5.1; run;"
  ))
  expect_equal(
    report_lines(r)[-1],
    c("          1     *", "          2    2.0", "          3     A")
  )
  r <- report_run(paste(
    "options missing=' ';",
    "data a; length t $8; input o t $ n; datalines;\n1 h .\n. b 3\n;\nrun;",
    "proc report data=a nowd missing; column o t n; define o / order; define t / display;",
    "define n / display; run;"
  ))
  expect_equal(trimws(report_lines(r)[-1]), c("b                 3", "1  h"))
})

test_that("outside R1 fails loud", {
  bad <- c(
    "column region, amount;",
    "column region amount; define amount / computed;",
    "column region amount; define region / across;",
    "column region amount; compute amount; endcomp;"
  )
  for (b in bad) {
    expect_error(
      sas_translate(paste(report_data, "proc report data=have nowd;", b, "run;")),
      class = "sasonr_unsupported"
    )
  }
})

test_that("a variable named like a statistic keyword needs DEFINE DISPLAY or ANALYSIS", {
  data <- "data a; input g $ n; datalines;
A 1
B 22
;
run;"
  expect_error(
    sas_run(paste(data, "proc report data=a nowd; column g n; run;")),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_run(paste(data, "proc report data=a nowd; column g n; define n / 'N'; run;")),
    class = "sasonr_unsupported"
  )
  r <- report_run(paste(
    data,
    "proc report data=a nowd; column g n; define n / display; run;"
  ))
  expect_identical(report_lines(r)[3], "  B                22")
  r <- report_run(paste(
    data,
    "proc report data=a nowd; column n; define n / analysis sum; run;"
  ))
  expect_identical(report_lines(r)[2], "         23")
})

test_that("the report is linear in the number of observations", {
  skip_if_not_perf()
  time_of <- function(n) {
    df <- data.frame(g = rep(c("a", "b"), length.out = n), x = seq_len(n))
    spec <- report_spec_fixture()
    st <- sas_settings(linesize = 132L, center = FALSE)
    system.time(sasonr:::report_compute(df, spec, st))[["elapsed"]]
  }
  t1 <- time_of(5000)
  t2 <- time_of(20000)
  expect_lt(t2 / max(t1, 0.01), 16)
})

test_that("FLOW breaks at the last blank among the first WIDTH characters", {
  w <- function(x, n, split = "/") {
    sasonr:::report_flow_lines(x, n, split, NULL)[[1L]]
  }
  expect_identical(w("short", 10L), "short")
  expect_identical(w("0123456789", 10L), "0123456789")
  expect_identical(w("exactly ten", 10L), c("exactly", "ten"))
  expect_identical(w("Skin and subcutaneous", 8L), c("Skin", "and", "subcutan", "eous"))
  expect_identical(w("two  blanks  between  words", 12L), c("two  blanks", " between", "words"))
  expect_identical(w("  leading blanks", 10L), c("  leading", "blanks"))
  expect_identical(w("well-known side", 8L), c("well-kno", "wn side"))
  expect_identical(w("first|second|third part", 8L, "|"), c("first", "second", "third", "part"))
  expect_identical(w("abc/def/ghi jkl/mno", 15L), c("abc", "def", "ghi jkl", "mno"))
  expect_identical(w("", 5L), "")
  expect_identical(w("Gastrointestinal disorders", 8L), c("Gastroin", "testinal", "disorder", "s"))
  expect_error(w(" Supercalifragilistic", 8L), class = "sasonr_unsupported")
  expect_error(w("a/ b", 8L), class = "sasonr_unsupported")
})

test_that("a FLOW row is as tall as its value; other columns sit on its first line", {
  r <- report_run(paste(
    "data a; length t $30 c $4; n = 1; t = 'one two three four'; c = 'aa'; output;",
    "n = 2; t = 'x'; c = 'bb'; output; run;",
    "proc report data=a nowd; column n t c; define n / display;",
    "define t / display 'Text' width=8 flow; define c / display; run;"
  ))
  expect_identical(
    report_lines(r),
    c(
      "          n  Text      c",
      "          1  one two   aa",
      "             three",
      "             four",
      "          2  x         bb"
    )
  )
})

test_that("DEFINE CENTER: trimmed text, whole formatted number, odd blank right", {
  r <- report_run(paste(
    "data a; length a $6; a = 'xy'; y = 1.5; output; a = 'xyz'; y = .; output; run;",
    "proc report data=a nowd; column a y; define a / display width=7 center;",
    "define y / display 'Why' width=7 format=6.2 center; run;"
  ))
  expect_identical(
    report_lines(r),
    c(
      "     a       Why",
      "    xy       1.50",
      "    xyz       ."
    )
  )
})

test_that("a character value wider than its column is cut without FLOW", {
  r <- report_run(paste(
    "data a; length t $20; t = 'exactly ten'; run;",
    "proc report data=a nowd; column t; define t / display width=10; run;"
  ))
  expect_identical(report_lines(r), c("  t", "  exactly te"))
})
