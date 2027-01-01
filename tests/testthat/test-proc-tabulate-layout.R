# PROC TABULATE layout builder (R/proc_tabulate_layout.R): one table -> one
# render model (spec 14 M2).

# The tables of the PROC TABULATE step `proc_code` after the data steps of
# `data_code`, computed directly (without the listing).
tab_layout_tables <- function(data_code, proc_code) {
  s <- sasonr:::SasSession$new()
  on.exit(s$close())
  sas_run(data_code, session = s)
  old <- sasonr:::sas_rt_active(s)
  on.exit(sasonr:::sas_rt_active(old), add = TRUE)
  withr::local_options(sasonr.strict = FALSE)
  step <- sas_parse(proc_code)$steps[[1]]
  decl <- sasonr:::tab_declared(step)
  tables <- Filter(function(x) identical(x$stmt, "table"), step$stmts)
  irs <- lapply(tables, sasonr:::tab_table_ir, decl = decl)
  inp <- sasonr:::proc_input(step, s$meta, s$last)
  sp <- sasonr:::tab_spec(step, decl, irs, inp)
  d <- tibble::as_tibble(get(inp$ds$name, envir = s$work))
  res <- withCallingHandlers(
    sasonr:::tabulate_compute(d, sp),
    sasonr_strict_warning = function(w) invokeRestart("muffleWarning")
  )
  res$tables
}

tab_layout_have <- "
data have;
  length grp $1;
  input grp $ v;
  datalines;
a 10
a 30
b 50
c 80
;
run;
"

test_that("a two-dimensional table becomes a grid of heading, corner, row-title and data cells", {
  tb <- tab_layout_tables(
    tab_layout_have,
    "proc tabulate data=have; class grp; var v; table grp, v*mean; run;"
  )[[1]]
  m <- sasonr.ods::layout_tabulate(tb, "listing")
  expect_s3_class(m, "sasonr_render_table")
  # heading rows v / Mean, the class-variable heading row grp, three levels
  expect_identical(m$grid, list(nhead = 2L, nbody = 4L, nrowhead = 1L))
  expect_identical(m$rows$part, c("head", "head", "rowhead", "body", "body", "body"))
  cl <- m$cells
  expect_identical(cl$part, c("head", "head", "box", rep("rowhead", 4), rep("body", 3)))
  body <- cl$part == "body"
  # the first data cell spans the class-variable heading row
  expect_identical(cl$r0[body], c(3L, 5L, 6L))
  expect_identical(cl$r1[body], c(4L, 5L, 6L))
  expect_identical(cl$value_num[body], c(20, 50, 80))
  expect_identical(m$cols$lst_width, c(NA, 12L))
  lines <- vapply(sasonr.ods:::render_cell_lines(m), paste, "", collapse = " ", USE.NAMES = FALSE)
  expect_identical(lines[body], c("       20.00", "       50.00", "       80.00"))
  expect_identical(lines[cl$part == "rowhead"], c("grp", "a", "b", "c"))
  # HTML and RTF trim the values
  h <- sasonr.ods::layout_tabulate(tb, "html")
  hl <- vapply(sasonr.ods:::render_cell_lines(h), paste, "", collapse = " ", USE.NAMES = FALSE)
  expect_identical(hl[h$cells$part == "body"], c("20.00", "50.00", "80.00"))
  expect_identical(h$label, "Procedure Tabulate: Table 1")
  expect_identical(h$box, NA_character_)
})

test_that("the layout builder is linear in the number of cells", {
  skip_if_not_perf()
  table_of <- function(n) {
    tab_layout_tables(
      paste0("data big; do i = 1 to ", n, "; grp = i; v = i; output; end; run;"),
      "proc tabulate data=big; class grp; var v; table grp, v*(n mean sum min max); run;"
    )[[1]]
  }
  time_of <- function(tb) {
    median(vapply(
      1:3,
      function(i) system.time(sasonr.ods::layout_tabulate(tb, "rtf"))[["elapsed"]],
      1
    ))
  }
  small <- table_of(250)
  large <- table_of(2000)
  ratio <- time_of(large) / max(time_of(small), 1e-3)
  # 8 times the cells: linear about 8, quadratic about 64
  expect_lt(ratio, 20)
})
