# Layouts and the PROC MEANS plan (layout.R, proc_means_ir.R) ---------------------

layout_means_code <- '
data a;
  input g $ h x y;
  format x 5.1;
  label y = "Why";
  datalines;
a 1 1 2
a 2 3 4
b 1 5 6
b 1 7 .
;
proc means data=a noprint;
  class g h;
  var x y;
  output out=m1 mean= sum(x)=sx n(y)=ny / autoname;
  output out=m2(drop=_type_ rename=(_freq_=nn)) mean(x)=mx max(y)=;
  output out=m3;
run;
proc summary data=a nway;
  by g;
  class h;
  id y;
  var x;
  output out=m4 std=sd / autolabel noinherit;
run;
'

layout_fields <- c("names", "types", "lengths", "formats", "informats", "labels", "disp")

test_that("sas_descriptor validates its variables", {
  ok <- new_descriptor(
    names = c("a", "b"),
    disp = c("A", "b"),
    types = c("num", "char"),
    lengths = c(8L, 3L),
    formats = list(NULL, NULL),
    informats = list(NULL, NULL),
    labels = list("x", NULL),
    sortedby = NULL
  )
  expect_true(descriptor_known(ok))
  bad <- function(...) {
    args <- S7::props(ok)
    new <- list(...)
    args[names(new)] <- new
    rlang::exec(new_descriptor, !!!args)
  }
  expect_error(bad(lengths = c(2L, 3L)), "3 to 8")
  expect_error(bad(lengths = c(8L, 0L)), "1 to 32767")
  expect_error(bad(types = c("num", "date")), "num")
  expect_error(bad(names = c("a", "a")), "unique")
  expect_error(bad(labels = list("x")), "one entry per variable")
  expect_false(descriptor_known(sas_layout_undetermined(reason = "ID values")))
})

test_that("a partial TRANSPOSE layout keeps the fixed and dynamic segments in order", {
  sp <- list(
    info = list(
      g = list(char = TRUE, len = 8L, disp = "g", fmt = NULL, informat = NULL, label = NULL),
      x = list(char = TRUE, len = 10L, disp = "x", fmt = NULL, informat = NULL, label = NULL)
    ),
    vars = "x",
    by = "g",
    copy = character(),
    name = "_name_",
    label = "_label_",
    prefix = "col",
    suffix = NULL,
    delimiter = ""
  )
  l <- transpose_partial_layout(sp)
  expect_true(S7::S7_inherits(l, sas_layout_partial))
  expect_false(descriptor_known(l))
  expect_identical(vapply(l@segments, `[[`, "", "kind"), c("fixed", "dynamic"))
  expect_identical(l@segments[[1]]$layout@names, c("g", "_name_"))
  rule <- l@segments[[2]]$rule
  expect_identical(rule$name_rule, "sequence")
  expect_identical(rule$prefix, "col")
  expect_identical(rule$type, "char")
  expect_identical(rule$length, 10L)
  u <- an_partial_uses(c("g", "col1", "col4"), l)
  expect_true(u$ok)
  expect_identical(u$expect, c("col1", "col4"))
  expect_false(an_partial_uses("_all_", l)$ok)
})

test_that("descriptor_meta() and descriptor_from_meta() keep the session metadata", {
  m <- descriptor_meta(proc_out_meta(list(
    list(name = "g", disp = "G", char = TRUE, len = 4L, label = "Group"),
    list(name = "x", disp = "x", char = FALSE, len = 8L, fmt = list(name = "f", w = 5L, d = 1L))
  )))
  expect_identical(descriptor_meta(descriptor_from_meta(m)), m)
})

test_that("proc_plan() of PROC MEANS gives the layouts the run makes", {
  r <- sas_run(layout_means_code)
  expect_identical(r$status, "ok")
  tr <- sas_translate(layout_means_code)
  planned <- list()
  for (st in tr$steps) {
    planned[names(st$meta)] <- st$meta
  }
  for (n in c("m1", "m2", "m3", "m4")) {
    expect_identical(S7::props(planned[[n]])[layout_fields], S7::props(r$meta[[n]])[layout_fields])
  }
  expect_identical(
    r$meta$m1@names,
    c("g", "h", "_type_", "_freq_", "x_mean", "y_mean", "sx", "ny")
  )
  expect_identical(
    Filter(Negate(is.null), stats::setNames(r$meta$m1@labels, r$meta$m1@names)),
    list(y_mean = "Why", ny = "Why")
  )
  expect_identical(r$meta$m2@names, c("g", "h", "nn", "mx", "y"))
  expect_identical(r$meta$m4@names, c("g", "h", "y", "_type_", "_freq_", "sd"))
  expect_identical(descriptor_value(r$meta$m4, "labels", "sd"), "x_StdDev")
  expect_null(descriptor_value(r$meta$m4, "formats", "sd"))
})

test_that("the R call and the SAS step build the same MEANS IR", {
  irs <- list()
  local_mocked_bindings(
    means_ir_of = function(sp) {
      ir <- rlang::exec(means_ir, !!!sp[setdiff(names(sp), means_spec_extra)])
      irs[[length(irs) + 1L]] <<- ir
      ir
    }
  )
  d <- data.frame(g = c("a", "a", "b"), x = c(1, 2, 4))
  res <- sas_proc_means(
    d,
    class = g,
    var = x,
    output = sas_means_output(out = "m", mean = mx),
    options = list(noprint = TRUE)
  )
  n_call <- length(irs)
  expect_gt(n_call, 0L)
  sas_run(
    "data d; input g $ x; datalines;\na 1\na 2\nb 4\n;\nproc means data=d noprint; class g; var x; output out=m mean=mx; run;"
  )
  ir_call <- irs[[n_call]]
  ir_step <- irs[[length(irs)]]
  same <- c("pname", "print", "stats", "vars", "class", "ids", "nway", "types")
  # (`info` is the input layout: a data frame here, a DATA step there)
  for (p in same) {
    expect_identical(S7::prop(ir_call, p), S7::prop(ir_step, p), label = p)
  }
  # (the OUTPUT statements apart from their SAS lines)
  no_line <- function(o) lapply(o, function(x) x[setdiff(names(x), "line")])
  expect_identical(no_line(ir_call@outputs), no_line(ir_step@outputs))
  expect_identical(names(res@out$m), c("g", "_TYPE_", "_FREQ_", "mx"))
})

test_that("proc_execute() fails loud when an output differs from its plan", {
  local_mocked_bindings(
    means_compute = function(df, sp) {
      list(
        tables = list(),
        data = list(
          m = list(
            data = tibble::tibble(z = 1),
            meta = proc_out_meta(list(list(name = "z", char = FALSE)))
          )
        ),
        events = character()
      )
    }
  )
  expect_error(
    sas_run(
      "data d; input x; datalines;\n1\n2\n;\nproc means data=d noprint; var x; output out=m mean=mx; run;",
      on_error = "abort"
    ),
    class = "sasonr_layout_mismatch"
  )
})

test_that("OUTPUT KEEPLEN of a short analysis variable fails loud", {
  code <- "data d; length x 4; input x; datalines;\n1\n2\n;\nproc means data=d noprint; var x; output out=m mean=mx / keeplen; run;"
  expect_error(sas_translate(code), class = "sasonr_unsupported")
})

test_that("a step reading a MEANS output translates before the run", {
  code <- paste0(layout_means_code, "\ndata b; set m1; z = x_mean + 1; run;\n")
  sc <- sas_script(sas_translate(code))
  expect_false(any(vapply(sc, function(n) identical(n$kind, "deferred"), NA)))
})
