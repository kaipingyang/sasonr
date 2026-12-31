# The PROC FREQ plan (proc_freq_ir.R) -----------------------------------------------

freq_layout_code <- '
data a;
  input g $ h x w;
  label x = "Ex";
  format h 3.;
  datalines;
a 1 1 2
a 2 3 1
b 1 . 1
b 2 7 0
;
proc freq data=a noprint;
  tables g / out=o1 outcum;
  tables g*h / out=o2(drop=percent rename=(count=n)) outpct sparse;
  tables g*h*x / out=o3 missing;
  weight w;
run;
proc sort data=a;
  by g;
run;
proc freq data=a noprint;
  by g;
  tables h*x / out=o4;
  output out=o5 n nmiss;
run;
data z;
  set o2;
run;
'

freq_layout_fields <- c(
  "names",
  "types",
  "lengths",
  "formats",
  "informats",
  "labels",
  "disp",
  "sortedby"
)

freq_planned <- function(code) {
  planned <- list()
  for (st in sas_translate(code)$steps) {
    planned[names(st$meta)] <- st$meta
  }
  planned
}

test_that("proc_plan() of PROC FREQ gives the layouts the run makes", {
  withr::local_options(sasonr.strict = FALSE)
  r <- suppressWarnings(sas_run(freq_layout_code))
  expect_identical(r$status, "ok")
  planned <- suppressWarnings(freq_planned(freq_layout_code))
  for (n in c("o1", "o2", "o3", "o4", "o5", "z")) {
    expect_identical(
      S7::props(planned[[n]])[freq_layout_fields],
      S7::props(r$meta[[n]])[freq_layout_fields],
      label = n
    )
  }
  expect_identical(r$meta$o1@names, c("g", "count", "percent", "cum_freq", "cum_pct"))
  expect_identical(r$meta$o2@names, c("g", "h", "n", "pct_row", "pct_col"))
  expect_identical(
    Filter(Negate(is.null), stats::setNames(r$meta$o3@labels, r$meta$o3@names)),
    list(x = "Ex", count = "Frequency Count", percent = "Percent of Total Frequency")
  )
  expect_identical(r$meta$o4@names, c("g", "h", "x", "count", "percent"))
  expect_identical(r$meta$o5@names, c("g", "n", "nmiss"))
})

test_that("the PROC FREQ plan leaves data-dependent layouts undetermined", {
  info <- list(
    a = list(disp = "a", char = TRUE, len = 1L),
    b = list(disp = "b", char = FALSE, len = 8L),
    c = list(disp = "c", char = FALSE, len = 8L)
  )
  rq <- function(vars, opts) list(vars = vars, opts = opts, line = 2)
  out <- function(name) list(name = name, options = list())
  ir <- freq_ir(
    data = "d",
    line = 1,
    print = FALSE,
    order = "internal",
    nlevels = FALSE,
    zeros = FALSE,
    requests = list(
      rq(c("a", "b", "c"), list(out = out("n3"), outpct = TRUE)),
      rq(c("a", "b"), list(out = out("t2"))),
      rq("a", list(out = out("t2")))
    ),
    exact = character(),
    info = info,
    output = list(name = "st", ds_opts = list(), kws = "chisq")
  )
  lay <- proc_plan(ir, layout_of_info(info))
  expect_named(lay, c("n3", "t2", "st"))
  expect_false(any(vapply(lay, descriptor_known, TRUE)))
  expect_match(lay$n3@reason, "OUTPCT")
  expect_match(lay$t2@reason, "same OUT=")
  expect_match(lay$st@reason, "more than one table request")
  # the continuity-adjusted chi-square of CHISQ is written for a 2x2 table only
  ir@requests <- list(rq(c("a", "b"), list()))
  expect_match(proc_plan(ir, layout_of_info(info))$st@reason, "2x2")
  ir@output$kws <- c("n", "pchi")
  expect_identical(
    proc_plan(ir, layout_of_info(info))$st@names,
    c("n", "_pchi_", "df_pchi", "p_pchi")
  )
})

test_that("a PROC FREQ data set that differs from its plan fails loud", {
  withr::local_options(sasonr.strict = FALSE)
  # a computation that writes another column than the plan
  local_mocked_bindings(
    freq_compute = function(df, sp) {
      m <- proc_out_meta(list(list(name = "g", disp = "g", char = TRUE, len = 1L)))
      list(tables = list(), data = list(o = list(data = df["g"], meta = m)), events = character())
    }
  )
  ir <- freq_ir(
    data = "d",
    line = 1,
    print = FALSE,
    order = "internal",
    nlevels = FALSE,
    zeros = FALSE,
    requests = list(list(
      vars = "g",
      opts = list(out = list(name = "o", options = list()), noprint = TRUE),
      line = 1
    )),
    exact = character(),
    info = list(g = list(disp = "g", char = TRUE, len = 1L)),
    output = NULL
  )
  expect_error(
    proc_execute(ir, tibble::tibble(g = c("a", "b"))),
    class = "sasonr_layout_mismatch"
  )
})
