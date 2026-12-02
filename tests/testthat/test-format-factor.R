# sas_format_factor() and sas_format_labelled() (spec 12 section 7b): the
# formatted values of a variable as a factor whose levels come in the order a
# procedure lists the class levels, and a VALUE format as haven value labels.
# The expected level orders are those the procedures list for the same data.

ff_settings <- function(...) {
  sas_settings(formats = rlang::inject(sas_proc_format(!!!list(...))))
}

ff_levels <- function(x, fmt = NULL, order = "internal", proc, missing = FALSE, ...) {
  levels(sas_format_factor(
    x,
    fmt = fmt,
    order = order,
    proc = proc,
    missing = missing,
    .settings = if (...length()) ff_settings(...) else sas_settings()
  ))
}

# PROC FREQ ------------------------------------------------------------------

test_that("PROC FREQ ORDER=FREQ breaks ties by the formatted value", {
  lf <- "lf 1 = 'Zzz' 2 = 'Aaa' 3 = 'Mmm'"
  expect_identical(
    ff_levels(c(1, 2, 3, 1, 2, 3), "lf.", "freq", "freq", value = lf),
    c("Aaa", "Mmm", "Zzz")
  )
  expect_identical(
    ff_levels(c(2, 2, 2, 1, 1, 3), "lf.", "freq", "freq", value = lf),
    c("Aaa", "Zzz", "Mmm")
  )
})

test_that("ORDER=INTERNAL with a format: lowest internal value of each level", {
  sz <- c(3, 1, 2, 3, 2, 1, 1)
  szf <- "szf 1 = 'Small' 2 = 'Medium' 3 = 'Large'"
  for (p in c("freq", "means", "summary", "tabulate")) {
    expect_identical(ff_levels(sz, "szf.", proc = p, value = szf), c("Small", "Medium", "Large"))
  }
  expect_identical(ff_levels(c(1, 1, 2, 2, 1, 2, 1), proc = "freq"), c("1", "2"))
})

test_that("PROC FREQ ORDER=FREQ and ORDER=DATA of character values", {
  g <- c("C", "C", "C", "A", "B", "B")
  expect_identical(ff_levels(g, order = "freq", proc = "freq"), c("C", "B", "A"))
  expect_identical(ff_levels(g, order = "data", proc = "freq"), c("C", "A", "B"))
})

test_that("PROC FREQ drops missing values unless MISSING, then lists them first", {
  g <- c(1, 1, 2, NA)
  f <- sas_format_factor(g, proc = "freq")
  expect_identical(levels(f), c("1", "2"))
  expect_identical(as.character(f), c("1", "1", "2", NA))
  f <- sas_format_factor(g, proc = "freq", missing = TRUE)
  expect_identical(levels(f), c(".", "1", "2"))
  expect_identical(as.character(f), c("1", "1", "2", "."))
})

test_that("PROC FREQ lists special missing values . A-Z then _", {
  x <- c(5, -3, ".Z", 0, ".", "._", ".A", -100, ".M", 2, ".A", 5, -3)
  x <- vapply(x, function(v) if (startsWith(v, ".")) sas_missing(v) else as.numeric(v), 1)
  expect_identical(
    ff_levels(x, proc = "freq", missing = TRUE),
    c(".", "A", "M", "Z", "_", "-100", "-3", "0", "2", "5")
  )
  expect_identical(ff_levels(x, proc = "freq"), c("-100", "-3", "0", "2", "5"))
})

# PROC MEANS / SUMMARY ----------------------------------------------------------

test_that("PROC MEANS ORDER=INTERNAL, FREQ and DATA", {
  g <- c("b", "a", "b", "a", "c", "b")
  expect_identical(ff_levels(g, proc = "means"), c("a", "b", "c"))
  expect_identical(ff_levels(g, order = "freq", proc = "means"), c("b", "a", "c"))
  expect_identical(ff_levels(g, order = "data", proc = "summary"), c("b", "a", "c"))
})

# PROC TABULATE ------------------------------------------------------------------

test_that("PROC TABULATE ORDER=FREQ and ORDER=DATA", {
  g <- c("c", "a", "b", "b", "a", "b")
  expect_identical(ff_levels(g, order = "freq", proc = "tabulate"), c("b", "a", "c"))
  expect_identical(ff_levels(g, order = "data", proc = "tabulate"), c("c", "a", "b"))
  o <- c("a", "b", "b", "c", "b", "c")
  expect_identical(ff_levels(o, order = "freq", proc = "tabulate"), c("b", "c", "a"))
})

test_that("PROC TABULATE ORDER=FREQ breaks ties by data order", {
  revf <- "revf 1 = 'Zulu' 2 = 'Mike' 3 = 'Alpha'"
  tie_a <- rep(c(2, 1, 3), c(4, 4, 2))
  tie_b <- rep(c(1, 2, 3), c(4, 4, 2))
  expect_identical(
    ff_levels(tie_a, "revf.", "freq", "tabulate", value = revf),
    c("Mike", "Zulu", "Alpha")
  )
  expect_identical(
    ff_levels(tie_b, "revf.", "freq", "tabulate", value = revf),
    c("Zulu", "Mike", "Alpha")
  )
  expect_identical(ff_levels(tie_a, order = "freq", proc = "tabulate"), c("2", "1", "3"))
})

test_that("PROC TABULATE ORDER=FORMATTED and blank values", {
  trt <- c(1, 2, 1, 2, 1, 2, 1, 2, 1)
  expect_identical(
    ff_levels(trt, "revf.", "formatted", "tabulate", value = "revf 1 = 'Zeta' 2 = 'Alpha'"),
    c("Alpha", "Zeta")
  )
  grp <- c("a", "a", "a", "b", "b", "b", "c", "c", "")
  f <- sas_format_factor(grp, order = "freq", proc = "tabulate")
  expect_identical(levels(f), c("a", "b", "c"))
  expect_true(is.na(f[9]))
})

test_that("PROC TABULATE MISSING keeps the missing level", {
  expect_identical(ff_levels(c(1, NA, 2), proc = "tabulate", missing = TRUE), c(".", "1", "2"))
})

# Values and arguments -----------------------------------------------------------

test_that("the factor holds the formatted value of every row", {
  f <- sas_format_factor(
    c("M", "F", "M"),
    fmt = "$sexf.",
    proc = "freq",
    .settings = ff_settings(value = "$sexf 'F' = 'Female' 'M' = 'Male'")
  )
  expect_s3_class(f, "factor")
  expect_identical(as.character(f), c("Male", "Female", "Male"))
  expect_identical(levels(f), c("Female", "Male"))
  expect_identical(levels(sas_format_factor(numeric(), proc = "freq")), character())
})

test_that("bad arguments are errors", {
  expect_error(sas_format_factor(1, order = "freq"), "proc", class = "sasonr_error")
  expect_error(sas_format_factor(1, proc = "report"), class = "sasonr_error")
  expect_error(sas_format_factor(list(1), proc = "freq"), class = "sasonr_error")
  expect_error(sas_format_factor(factor("a"), proc = "freq"), class = "sasonr_error")
  expect_error(sas_format_factor("a", fmt = "5.1", proc = "freq"), class = "sasonr_error")
  expect_error(sas_format_factor(1, fmt = c("a.", "b."), proc = "freq"), class = "sasonr_error")
  expect_error(sas_format_factor(1, proc = "freq", missing = NA), class = "sasonr_error")
  expect_error(
    sas_format_factor(1, proc = "freq", .settings = list()),
    class = "sasonr_error"
  )
})

test_that("an unknown format fails loud", {
  expect_error(
    sas_format_factor(1, fmt = "nosuchfmt.", proc = "freq"),
    class = "sasonr_unsupported"
  )
})

# Fail loud ------------------------------------------------------------------------

test_that("orders without established level rules fail loud", {
  expect_error(
    sas_format_factor(c("b", "a"), order = "formatted", proc = "freq"),
    "ORDER=FORMATTED",
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_format_factor(c("b", "a"), order = "formatted", proc = "means"),
    "ORDER=FORMATTED",
    class = "sasonr_unsupported"
  )
  # PROC MEANS ORDER=FREQ with tied counts
  expect_error(
    sas_format_factor(c("b", "a", "a", "b"), order = "freq", proc = "means"),
    "tied",
    class = "sasonr_unsupported"
  )
  # PROC FREQ ORDER=FREQ ties of unformatted numbers whose text and value orders differ
  expect_error(
    sas_format_factor(c(10, 9), order = "freq", proc = "freq"),
    "tied",
    class = "sasonr_unsupported"
  )
  expect_identical(ff_levels(c(2, 1), order = "freq", proc = "freq"), c("1", "2"))
  # PROC MEANS MISSING with missing values
  expect_error(
    sas_format_factor(c(1, NA), proc = "means", missing = TRUE),
    "MISSING",
    class = "sasonr_unsupported"
  )
  expect_identical(ff_levels(c(2, 1), proc = "means", missing = TRUE), c("1", "2"))
})

test_that("two levels with the same text fail loud", {
  expect_error(
    sas_format_factor(c(1, 1 + 1e-15), proc = "means"),
    "same text",
    class = "sasonr_unsupported"
  )
})

# haven::labelled ----------------------------------------------------------------

test_that("a discrete numeric VALUE format gives value labels", {
  skip_if_not_installed("haven")
  y <- sas_format_labelled(
    c(1, 0, 1, NA),
    fmt = "yn.",
    .settings = ff_settings(value = "yn 1 = 'Yes' 0 = 'No'")
  )
  expect_s3_class(y, "haven_labelled")
  expect_identical(unclass(haven::zap_labels(y)), c(1, 0, 1, NA))
  expect_identical(attr(y, "labels"), c(No = 0, Yes = 1))
  expect_identical(as.character(haven::as_factor(y)), c("Yes", "No", "Yes", NA))
})

test_that("a discrete character VALUE format gives value labels", {
  skip_if_not_installed("haven")
  y <- sas_format_labelled(
    c("M", "F"),
    fmt = "$sexf.",
    .settings = ff_settings(value = "$sexf 'M' = 'Male' 'F' = 'Female'")
  )
  expect_identical(attr(y, "labels"), c(Female = "F", Male = "M"))
  expect_identical(as.character(haven::zap_labels(y)), c("M", "F"))
})

test_that("labels are the text PUT writes with the width of the format", {
  skip_if_not_installed("haven")
  st <- ff_settings(value = "t (default = 3) 1 = 'Long' 2 = 'Lo'")
  expect_identical(attr(sas_format_labelled(1, "t.", .settings = st), "labels"), c(Lon = 1, Lo = 2))
  expect_identical(
    attr(sas_format_labelled(1, "t6.", .settings = st), "labels"),
    c(Long = 1, Lo = 2)
  )
})

test_that("formats that are not discrete fail loud", {
  skip_if_not_installed("haven")
  st <- ff_settings(
    value = "ag low -< 18 = 'Child' 18 - high = 'Adult'",
    value = "oth 1 = 'One' other = 'Other'",
    value = "yn 1 = 'Yes' 0 = 'No'",
    value = "nest 1 = 'One' 2 = [yn.]",
    value = "mis 1 = 'One' . = 'Missing'",
    value = "$rg 'A' - 'C' = 'Low'",
    picture = "pic low - high = '009'"
  )
  for (f in c("ag.", "oth.", "nest.", "mis.", "pic.")) {
    expect_error(sas_format_labelled(1, f, .settings = st), class = "sasonr_unsupported")
  }
  expect_error(sas_format_labelled("A", "$rg.", .settings = st), class = "sasonr_unsupported")
  expect_error(sas_format_labelled(1, "5.1"), class = "sasonr_unsupported")
  expect_error(sas_format_labelled(1, "nosuch."), class = "sasonr_unsupported")
  # special missing values in the data
  expect_error(
    sas_format_labelled(sas_missing(".A"), "yn.", .settings = st),
    class = "sasonr_unsupported"
  )
  expect_error(sas_format_labelled("A", "yn.", .settings = st), class = "sasonr_error")
})
