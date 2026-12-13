# The render model of spec 14 section A (R/ods_render_model.R).

# A 2 x 3 table: one heading row with a column span over columns 2-3 and a
# row-title cell spanning both rows in column 1; one body row.
rm_small <- function() {
  cells <- render_cells(
    r0 = c(1L, 1L, 2L, 2L),
    r1 = c(2L, 1L, 2L, 2L),
    c0 = c(1L, 2L, 2L, 3L),
    c1 = c(1L, 3L, 2L, 3L),
    part = c("box", "head", "body", "body"),
    nline = c(1L, 2L, 1L, 1L),
    value_num = c(NA, NA, 1.5, NA),
    value_chr = c(NA, NA, NA, "x"),
    type = c("char", "char", "num", "char"),
    just = c("l", "c", "d", "l"),
    element = c("BoxHeader", "Header", "Data", "Data"),
    style = c(NA, 1L, NA, NA)
  )
  new_sasonr_render_table(
    nhead = 1L,
    nrowhead = 1L,
    cells = cells,
    lines = c("", "Mean", "Std", "1.50", "x"),
    rows = render_rows(2L, part = c("head", "body"), header = c(TRUE, FALSE)),
    cols = render_cols(3L, role = c("rowtitle", "stat", "stat"), lst_width = c(8L, 6L, 6L)),
    styles = list(list(font_weight = "bold")),
    split = "tabulate",
    frame = "tabulate"
  )
}

test_that("a render table is built from columns and validates", {
  x <- rm_small()
  expect_s3_class(x, "sasonr_render_table")
  expect_identical(x$grid, list(nhead = 1L, nbody = 1L, nrowhead = 1L))
  expect_identical(nrow(x$cells), 4L)
  expect_identical(x$cells$r1, c(2L, 1L, 2L, 2L))
  expect_identical(x$cells$valign, rep("t", 4))
  expect_identical(x$cols$width, rep(NA_real_, 3))
  expect_identical(x$cols$repeated, rep(FALSE, 3))
  expect_identical(x$rows$header, c(TRUE, FALSE))
  expect_invisible(validate_sasonr_render_table(x))
  expect_identical(validate_sasonr_render_table(x), x)
})

test_that("the lines of each cell are recovered from the flat vector", {
  x <- rm_small()
  expect_identical(
    unname(render_cell_lines(x)),
    list("", c("Mean", "Std"), "1.50", "x")
  )
})

test_that("cell positions expand spans row-major within a cell", {
  cells <- render_cells(r0 = c(1L, 1L), r1 = c(2L, 2L), c0 = c(1L, 2L), c1 = c(1L, 3L))
  p <- render_cell_positions(cells, nr = 2L)
  # cell 1: (1,1) (2,1); cell 2: (1,2) (1,3) (2,2) (2,3)
  expect_identical(p$cell, c(1L, 1L, 2L, 2L, 2L, 2L))
  expect_identical(p$pos, c(1L, 2L, 3L, 5L, 4L, 6L))
})

test_that("overlapping cells and uncovered positions fail", {
  x <- rm_small()
  y <- x
  y$cells$c1[3] <- 3L # body cell 3 now covers (2,3) too
  y$cells <- y$cells[c(1, 2, 3), ]
  y$lines <- y$lines[1:4]
  expect_no_error(validate_sasonr_render_table(y))
  z <- x
  z$cells$c1[3] <- 3L
  expect_error(
    validate_sasonr_render_table(z),
    "overlapping cells",
    class = "sasonr_internal_error"
  )
  w <- x
  w$cells$r1[1] <- 1L # (2,1) uncovered
  expect_error(
    validate_sasonr_render_table(w),
    "a grid position without a cell \\(row 2, column 1\\)",
    class = "sasonr_internal_error"
  )
  # cell 3 moved to (1,2) and cell 2 to (2,3): (2,3) twice
  v <- x
  v$cells$r0[3] <- 1L
  v$cells$r1[3] <- 1L
  v$cells[2, c("r0", "r1", "c0", "c1")] <- list(2L, 2L, 3L, 3L)
  expect_error(validate_sasonr_render_table(v), "overlapping cells 2 and 4 at row 2, column 3")
})

test_that("the table validator checks fields and codes", {
  x <- rm_small()
  bad <- function(f) {
    expect_error(validate_sasonr_render_table(f(x)), class = "sasonr_internal_error")
  }
  bad(function(x) {
    x$cells$r1[2] <- 3L
    x
  })
  bad(function(x) {
    x$cells$just[1] <- "x"
    x
  })
  bad(function(x) {
    x$cells$part[1] <- "foot"
    x
  })
  bad(function(x) {
    x$cells$style[1] <- 2L
    x
  })
  bad(function(x) {
    x$lines <- x$lines[-1]
    x
  })
  bad(function(x) {
    x$cells$nline[1] <- 0L
    x$lines <- x$lines[-1]
    x
  })
  bad(function(x) {
    x$cols$role[1] <- "row"
    x
  })
  bad(function(x) {
    x$split <- "panel"
    x
  })
  bad(function(x) {
    x$grid$nhead <- 2L
    x
  })
  bad(function(x) {
    x$cells$element[1] <- ""
    x
  })
  expect_error(validate_sasonr_render_table(list()), "not a list of class")
})

test_that("an empty table is valid", {
  x <- new_sasonr_render_table(
    nhead = 0L,
    nrowhead = 0L,
    cells = render_cells(integer(), c0 = integer()),
    lines = character(),
    rows = render_rows(0L),
    cols = render_cols(0L)
  )
  expect_no_error(validate_sasonr_render_table(x))
})

rm_doc <- function() {
  new_sasonr_render_doc(
    titles = render_runs(
      line = c(1L, 1L, 3L),
      seg = c(1L, 2L, 1L),
      just = c("l", "r", "c"),
      kind = c("text", "field", "text"),
      text = c("Study A", "page", "Listing 1")
    ),
    footnotes = render_runs(1L, text = "Source: ADSL"),
    tables = list(rm_small(), rm_small()),
    items = render_items(
      kind = c("table", "break", "table"),
      table = c(1L, NA, 2L),
      byline = c("SEX=F", NA, "SEX=M"),
      brk = c(NA, "section", NA)
    ),
    options = render_doc_options(bodytitle = TRUE)
  )
}

test_that("a render doc holds titles, footnotes, tables and items", {
  d <- rm_doc()
  expect_s3_class(d, "sasonr_render_doc")
  expect_identical(d$titles$line, c(1L, 1L, 3L))
  expect_identical(d$footnotes$just, "c")
  expect_identical(d$items$byline, c("SEX=F", NA, "SEX=M"))
  expect_identical(d$options$startpage, "yes")
  expect_identical(validate_sasonr_render_doc(d), d)
  expect_no_error(validate_sasonr_render_doc(new_sasonr_render_doc()))
})

test_that("the doc validator checks runs, items and options", {
  d <- rm_doc()
  bad <- function(f) expect_error(validate_sasonr_render_doc(f(d)), class = "sasonr_internal_error")
  bad(function(d) {
    d$titles$line[3] <- 11L
    d
  })
  bad(function(d) {
    d$titles$text[2] <- "date"
    d
  })
  bad(function(d) {
    d$titles <- d$titles[c(3, 1, 2), ]
    d
  })
  bad(function(d) {
    d$items$table[3] <- 3L
    d
  })
  bad(function(d) {
    d$items$brk[2] <- "page"
    d
  })
  bad(function(d) {
    d$items$byline[2] <- "X"
    d
  })
  bad(function(d) {
    d$options$orientation <- "upside"
    d
  })
  bad(function(d) {
    d$options$bodytitle <- NA
    d
  })
  bad(function(d) {
    d$tables[[2]]$cells$c1[3] <- 3L
    d
  })
  d2 <- d
  d2$tables[[2]]$cells$c1[3] <- 3L
  expect_no_error(validate_sasonr_render_doc(d2, deep = FALSE))
})

# Performance tier ------------------------------------------------------------

rm_grid <- function(nr, nc) {
  n <- nr * nc
  new_sasonr_render_table(
    nhead = 1L,
    nrowhead = 1L,
    cells = render_cells(
      r0 = rep(seq_len(nr), times = nc),
      c0 = rep(seq_len(nc), each = nr),
      part = "body"
    ),
    lines = rep("1.0", n),
    rows = render_rows(nr),
    cols = render_cols(nc)
  )
}

test_that("building and validating a render table is linear in the cells", {
  skip_if_not_perf()
  t_of <- function(nr) {
    best <- Inf
    for (i in 1:5) {
      t0 <- proc.time()[["elapsed"]]
      for (k in 1:20) {
        validate_sasonr_render_table(rm_grid(nr, 10L))
      }
      best <- min(best, proc.time()[["elapsed"]] - t0)
    }
    best
  }
  t1 <- t_of(100L) # 1k cells
  t4 <- t_of(400L) # 4k cells
  expect_lt(t4 / max(t1, 1e-3), 8)
})
