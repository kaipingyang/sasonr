# Missing-value places of nested arithmetic: the arithmetic of an assignment
# stops at a missing value made by an operation (mv_zone.R); elsewhere every
# operation records its place.

mvz_data <- c(
  "datalines;",
  ". 1 . 1 0 10",
  "1 1 . 1 0 20",
  ". . . . 0 30",
  "1 1 1 1 0 40",
  "1 . 1 . 0 50",
  ". 1 1 1 0 60",
  ";",
  "run;"
)

# The places of the "Missing values were generated" NOTE of `r`, as counts
# named "line:column".
mvz_places <- function(r) {
  l <- sas_log(r, echo = FALSE)
  k <- grep("^NOTE: Missing values were generated", l)
  expect_length(k, 1L)
  j <- k + 2L
  lines <- character()
  while (j <= length(l) && grepl("^ +[0-9]+ at [0-9]+:[0-9]+", l[j])) {
    lines <- c(lines, l[j])
    j <- j + 1L
  }
  m <- regmatches(lines, gregexpr("[0-9]+ at [0-9]+:[0-9]+", lines))
  m <- unlist(m)
  stats::setNames(as.integer(sub(" at.*", "", m)), sub(".* at ", "", m))
}

test_that("nested arithmetic of an assignment stops at a generated missing value", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- c(
    "data f;",
    "  input a b c d z x;",
    "  w1 = (a + b) * (c + d) + 0;",
    "  w4 = (a + b) max (c + d);",
    "  v3 = (a + b) ** -c;",
    "  v11 = (a ** 2) ** (c + d);",
    "  v18 = (- (a + b)) ** c;",
    "  y12 = sqrt(d) * (a + b);",
    "  y14 = (1 / z + a) * (c + d);",
    "  t + (a + b) * (c + d);",
    mvz_data
  )
  expected <- c(
    "3:11" = 4L,
    "3:21" = 1L,
    "4:11" = 4L,
    "4:23" = 1L,
    "5:11" = 4L,
    "5:20" = 1L,
    "6:12" = 3L,
    "6:18" = 5L,
    "6:24" = 4L,
    "7:15" = 4L,
    "7:21" = 1L,
    "8:9" = 2L,
    "8:22" = 4L,
    "10:10" = 4L,
    "10:20" = 1L
  )
  out <- list()
  for (lv in c("auto", "L3")) {
    r <- sas_run(paste(code, collapse = "\n"), level = lv)
    expect_identical(mvz_places(r)[names(expected)], expected, label = lv)
    expect_length(mvz_places(r), length(expected))
    l <- sas_log(r, echo = FALSE)
    expect_identical(sum(grepl("Division by zero detected at line 9 column 12", l)), 6L)
    # MAX of a missing value made by + and a number: missing (the operator
    # does not run)
    expect_identical(r$work$f$w4, c(NA, NA, NA, 2, NA, NA))
    out[[lv]] <- r$work$f
  }
  expect_identical(out$auto, out$L3)
})

test_that("arithmetic under a comparison or in an IF condition records every place", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- c(
    "data f;",
    "  input a b c d z x;",
    "  w2 = (a + b) * (c + d) > 0;",
    "  if a + b + c > 0 then w9 = 1;",
    "  y3 = -(a + b) > 0;",
    mvz_data
  )
  expected <- c(
    "3:11" = 4L,
    "3:16" = 5L,
    "3:21" = 4L,
    "4:8" = 4L,
    "4:12" = 5L,
    "5:12" = 8L
  )
  for (lv in c("auto", "L3")) {
    r <- sas_run(paste(code, collapse = "\n"), level = lv)
    expect_identical(mvz_places(r), expected, label = lv)
  }
})

test_that("a LAG call after an operation turns the stop off; before it, not", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- c(
    "data f;",
    "  input a b c d z x;",
    "  y1 = (a + b) * (c + d) + lag(x);",
    "  y2 = lag(x) + (a + b) * (c + d);",
    "  v13 = (a + 1) * lag(x);",
    mvz_data
  )
  expected <- c(
    "3:11" = 4L,
    "3:16" = 5L,
    "3:21" = 4L,
    "3:26" = 5L,
    "4:20" = 4L,
    "4:30" = 1L,
    "5:12" = 3L,
    "5:17" = 3L
  )
  out <- list()
  for (lv in c("auto", "L3")) {
    r <- sas_run(paste(code, collapse = "\n"), level = lv)
    expect_identical(mvz_places(r), expected, label = lv)
    expect_identical(r$work$f$v13, c(NA, 20, NA, 60, 80, NA))
    out[[lv]] <- r$work$f
  }
  expect_identical(out$auto, out$L3)
})

test_that("a function operand after a stop does not run", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- c(
    "data f;",
    "  input a e;",
    "  y7 = (a + 1) * sqrt(e);",
    "datalines;",
    ". -1",
    "1 -1",
    ";",
    "run;"
  )
  for (lv in c("auto", "L3")) {
    r <- sas_run(paste(code, collapse = "\n"), level = lv)
    l <- sas_log(r, echo = FALSE)
    expect_identical(
      sum(grepl("Invalid argument to function SQRT", l, fixed = TRUE)),
      1L,
      label = lv
    )
    expect_identical(mvz_places(r), c("3:11" = 1L, "3:16" = 1L), label = lv)
  }
})

test_that("vectorised code stops row by row, as the row loop", {
  withr::local_options(sasonr.step_notes = TRUE)
  code <- paste(
    c(
      "data f;",
      "  input a b c d z x;",
      "  v1 = (a + b) * (c + d);",
      "  v2 = (a + b) * abs(c);",
      "  v3 = (a + b) max (c + d);",
      "  v4 = sqrt(d) * (a + b);",
      "  t + (a + b) * (c + d);",
      mvz_data
    ),
    collapse = "\n"
  )
  r <- sas_run(code)
  rows <- sas_run(code, level = "L3")
  expect_identical(r$work, rows$work)
  expect_identical(unclass(sas_log(r)), unclass(sas_log(rows)))
  txt <- paste(as.character(sas_script(r)), collapse = "\n")
  expect_false(grepl("ran row by row", txt, fixed = TRUE))
  expect_match(txt, "sas_rt_zone(", fixed = TRUE)
  expect_identical(
    mvz_places(r)[c("3:11", "3:21", "5:11", "5:23", "7:10", "7:20")],
    c("3:11" = 4L, "3:21" = 1L, "5:11" = 4L, "5:23" = 1L, "7:10" = 4L, "7:20" = 1L)
  )
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt, keep.source = FALSE), env))
  expect_identical(sas_work(env$s), r$work)
})
