# The procedure result object (spec 12 section 6).

test_that("the result object has the fields of spec 12 and validates them", {
  r <- sasonr:::new_sasonr_proc_result()
  expect_s3_class(r, c("sasonr_proc_result", "list", "S7_object"), exact = TRUE)
  expect_true(S7::S7_inherits(r))
  expect_named(
    r,
    c(
      "tables",
      "out",
      "listing",
      "lst",
      "messages",
      "status",
      "macro",
      "pages",
      "groups",
      "diag",
      "call",
      "obs",
      "ods",
      "macros",
      "plan"
    )
  )
  expect_identical(sasonr:::validate_sasonr_proc_result(r), r)
  bad <- function(...) {
    x <- sasonr:::new_sasonr_proc_result(...)
    expect_error(sasonr:::validate_sasonr_proc_result(x), class = "sasonr_internal_error")
  }
  bad(tables = list(data.frame(a = 1)))
  bad(out = list(data.frame(a = 1)))
  bad(out = list(a = data.frame(a = 1)))
  bad(macros = "x")
  bad(macros = c(a = NA_character_))
  bad(plan = list())
  bad(listing = 1)
  bad(messages = NA_character_)
  bad(status = "done")
  bad(macro = list(sysinfo = "0"))
  bad(macro = list(list(value = "0")))
  bad(diag = list())
  bad(call = "sas_proc_means()")
  bad(obs = list(read = 3))
  bad(ods = list(proc = "means"))
  ok <- sasonr:::new_sasonr_proc_result(
    out = list(a = list(data = data.frame(x = 1), meta = list())),
    macro = list(sysinfo = list(value = "0", unknown = NULL))
  )
  expect_identical(sasonr:::validate_sasonr_proc_result(ok), ok)
  expect_error(sasonr:::validate_sasonr_proc_result(unclass(ok)), class = "sasonr_internal_error")
})

test_that("a result prints its listing, or one line when it has none", {
  r <- sasonr:::new_sasonr_proc_result(listing = c("The MEANS Procedure", "", "N  Mean"))
  expect_identical(format(r), c("The MEANS Procedure", "", "N  Mean"))
  expect_output(print(r), "The MEANS Procedure\n\nN  Mean")
  expect_output(v <- withVisible(print(r)))
  expect_false(v$visible)
  r <- sasonr:::new_sasonr_proc_result(
    out = list(stats = list(data = data.frame(x = 1), meta = list())),
    messages = "NOTE: x"
  )
  expect_identical(
    format(r),
    "<sasonr procedure result: 0 ODS tables, 1 output data set (STATS), 1 message, no listing>"
  )
})
