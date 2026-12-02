# Which dplyr / tidyr / haven verbs keep which attributes. These tests check
# the behaviour of those packages (not of sasonr): the column-attribute design
# (stamps, defaults, the sort-order check) relies on it.

# A bare column with the attributes sasonr and haven put on columns.
attr_col <- function(x, var) {
  attr(x, "label") <- paste("label of", var)
  attr(x, "format.sas") <- if (is.character(x)) "$CHAR8." else "DATE9."
  attr(x, "sasonr.length") <- 8L
  attr(x, "sasonr.var") <- var
  x
}

attr_df <- function() {
  df <- tibble::tibble(g = c("a", "a", "b"), x = c(3, 1, 2), c = c("p", "q", "r"))
  df$g <- attr_col(df$g, "g")
  df$x <- attr_col(df$x, "x")
  df$c <- attr_col(df$c, "c")
  attr(df, "label") <- "data set label"
  attr(df, "sasonr.sortedby") <- list(vars = "x", descending = FALSE)
  df
}

col_attr_names <- c("label", "format.sas", "sasonr.length", "sasonr.var")

expect_col_attrs <- function(x, var) {
  expect_identical(attr(x, "label"), paste("label of", var))
  expect_identical(attr(x, "sasonr.var"), var)
  expect_false(is.null(attr(x, "format.sas")))
  expect_identical(attr(x, "sasonr.length"), 8L)
}

expect_bare <- function(x) {
  for (a in col_attr_names) {
    expect_null(attr(x, a))
  }
}

test_that("filter(), arrange() and slice() keep column attributes (D.2-1)", {
  df <- attr_df()
  for (out in list(dplyr::filter(df, x > 1), dplyr::arrange(df, x), dplyr::slice(df, 2:3))) {
    expect_col_attrs(out$x, "x")
    expect_col_attrs(out$c, "c")
  }
})

test_that("ungrouped mutate(y = x * 2) copies all attributes; if_else() gives a bare column (D.2-2)", {
  df <- attr_df()
  out <- dplyr::mutate(df, y = x * 2, z = dplyr::if_else(x > 1, x, 0))
  expect_col_attrs(out$y, "x")
  expect_bare(out$z)
})

test_that("grouped mutate() keeps attributes with one group and drops them with two (D.2-3)", {
  df <- attr_df()
  one <- df |> dplyr::filter(g == "a") |> dplyr::group_by(g) |> dplyr::mutate(x = x + 1)
  expect_col_attrs(one$x, "x")
  two <- df |> dplyr::group_by(g) |> dplyr::mutate(x = x + 1)
  expect_bare(two$x)
})

test_that("summarise() drops data-frame attributes; group keys keep column attributes (D.2-4)", {
  df <- attr_df()
  out <- df |> dplyr::group_by(g) |> dplyr::summarise(n = dplyr::n())
  expect_null(attr(out, "label"))
  expect_null(attr(out, "sasonr.sortedby"))
  expect_col_attrs(out$g, "g")
})

test_that("left_join() keeps x's data-frame attributes; key attributes survive only without a cast (D.2-5)", {
  df <- attr_df()
  y <- tibble::tibble(x = c(1, 2, 3), w = c(10, 20, 30))
  out <- dplyr::left_join(df, y, by = "x")
  expect_identical(attr(out, "label"), "data set label")
  expect_identical(attr(out, "sasonr.sortedby"), attr(df, "sasonr.sortedby"))
  expect_col_attrs(out$x, "x")
  # an integer key in x joined to a double key in y: cast to double
  xi <- tibble::tibble(k = attr_col(c(1L, 2L), "k"))
  yd <- tibble::tibble(k = c(1, 2), w = c(5, 6))
  out2 <- dplyr::left_join(xi, yd, by = "k")
  expect_identical(typeof(out2$k), "double")
  expect_bare(out2$k)
})

test_that("bind_rows() keeps the first input's data-frame attributes and drops bare-column attributes (D.2-6)", {
  a <- attr_df()
  b <- attr_df()
  attr(b, "label") <- "second"
  out <- dplyr::bind_rows(a, b)
  expect_identical(attr(out, "label"), "data set label")
  expect_bare(out$x)
  expect_bare(out$c)
})

test_that("bind_rows() keeps the variable label of haven_labelled columns, first wins (D.2-6)", {
  skip_if_not_installed("haven")
  a <- tibble::tibble(x = haven::labelled(c(1, 2), c(one = 1), label = "first"))
  b <- tibble::tibble(x = haven::labelled(c(3), c(three = 3), label = "second"))
  out <- dplyr::bind_rows(a, b)
  expect_identical(attr(out$x, "label"), "first")
})

test_that("pivot_longer() keeps a single value column's attributes and drops them for two (D.2-7)", {
  skip_if_not_installed("tidyr")
  df <- tibble::tibble(
    id = attr_col(c(1, 2), "id"),
    a = attr_col(c(3, 4), "a"),
    b = attr_col(c(5, 6), "b")
  )
  one <- tidyr::pivot_longer(df, "a")
  expect_col_attrs(one$value, "a")
  expect_col_attrs(one$id, "id")
  two <- tidyr::pivot_longer(df, c("a", "b"))
  expect_bare(two$value)
  expect_col_attrs(two$id, "id")
})

test_that("pivot_wider() copies the value column's attributes to every new column (D.2-7)", {
  skip_if_not_installed("tidyr")
  df <- tibble::tibble(
    id = c(1, 1, 2, 2),
    name = c("a", "b", "a", "b"),
    v = attr_col(c(1, 2, 3, 4), "v")
  )
  out <- tidyr::pivot_wider(df, names_from = "name", values_from = "v")
  expect_col_attrs(out$a, "v")
  expect_col_attrs(out$b, "v")
})

test_that("pivot verbs drop data-frame attributes (D.2-7)", {
  skip_if_not_installed("tidyr")
  df <- attr_df()
  out <- tidyr::pivot_longer(df, "x")
  expect_null(attr(out, "label"))
  expect_null(attr(out, "sasonr.sortedby"))
})

test_that("ungroup() drops custom data-frame attributes; group_by() keeps them (D.2-8)", {
  df <- attr_df()
  gd <- dplyr::group_by(df, g)
  expect_identical(attr(gd, "sasonr.sortedby"), attr(df, "sasonr.sortedby"))
  out <- dplyr::ungroup(gd)
  expect_s3_class(out, "tbl_df")
  expect_false(inherits(out, "grouped_df"))
  expect_null(attr(out, "sasonr.sortedby"))
  expect_null(attr(out, "label"))
})

test_that("arrange() keeps a sort indicator while reordering the rows", {
  df <- attr_df()
  out <- dplyr::arrange(df, dplyr::desc(x))
  expect_identical(as.numeric(out$x), c(3, 2, 1))
  expect_identical(attr(out, "sasonr.sortedby"), list(vars = "x", descending = FALSE))
})
