# OUTPUT in the procedure form of the DATA step (spec 20 section 0, "API
# naming, finalised"; R/data_step_form.R): several sas_data_output() calls
# per data set, every data set of the step, the implicit output, RENAME, the
# recorder that collects them once the step's function returns, and the
# translator that writes OUTPUT statements as these calls.

dom_have <- data.frame(id = c(1, 2, 3), x = c(-1, 2, 5))

# The WORK members and metadata of a program run through its translated
# form (the default) and row by row (`level = "L3"`, the program path's
# reference).
dom_ab <- function(code, work = list(have = dom_have)) {
  a <- sas_run(code, work = work)
  b <- sas_run(code, work = work, level = "L3")
  expect_identical(a$work, b$work)
  expect_identical(a$meta[names(a$work)], b$meta[names(b$work)])
  invisible(a)
}

dom_script <- function(code, work = list(have = dom_have)) {
  paste(as.character(sas_script(sas_run(code, work = work), log = "none")), collapse = "\n")
}

test_that("several calls to one data set write by row, then by call", {
  s <- sas_session(work = list(have = dom_have))
  s |>
    sas_data_step(
      data = "a",
      set = "have",
      \(df) {
        df |>
          dplyr::mutate(trtn = 1) |>
          sas_data_output("a", .when = sas_gt(x, 0)) |>
          dplyr::mutate(trtn = 4) |>
          sas_data_output("a")
      }
    )
  a <- sas_work(s)$a
  expect_identical(a$id, c(1, 2, 2, 3, 3))
  expect_identical(a$trtn, c(4, 1, 4, 1, 4))
})

test_that("the translator writes OUTPUT statements as sas_data_output() calls", {
  code <- "data a; set have; if x > 0 then do; x = 0; output; end; y = 1; output; run;"
  txt <- dom_script(code)
  expect_false(grepl("sas_rt_snap", txt, fixed = TRUE))
  expect_false(grepl("sas_step()", txt, fixed = TRUE))
  # the condition reads x, which the block assigns: captured once, by name
  expect_match(txt, ".if_x_pos = sas_true(sas_gt(x, 0))", fixed = TRUE)
  expect_match(txt, '.when = .if_x_pos', fixed = TRUE)
  r <- dom_ab(code)
  expect_identical(r$work$a$x, c(-1, 0, 0, 0, 0))
  expect_identical(r$work$a$y, c(1, NA, 1, NA, 1))
  # the mask never goes out
  expect_identical(names(r$work$a), c("id", "x", "y"))
})

test_that("a condition not reassigned before its use is written where it is used", {
  code <- "data a; set have; trtn = 1; if x > 1 then output; trtn = 4; output; run;"
  txt <- dom_script(code)
  expect_match(txt, ".when = !is.na(x) & x > 1", fixed = TRUE)
  expect_false(grepl(".if_", txt, fixed = TRUE))
  r <- dom_ab(code)
  expect_identical(r$work$a$trtn, c(4, 1, 4, 1, 4))
})

test_that("OUTPUT without names writes to every data set of the step", {
  code <- "data a b; set have; if x > 1 then output a; trtn = 4; output; run;"
  txt <- dom_script(code)
  expect_match(txt, 'data = c("a", "b")', fixed = TRUE)
  r <- dom_ab(code)
  expect_identical(r$work$a$id, c(1, 2, 2, 3, 3))
  expect_identical(r$work$b$id, c(1, 2, 3))
  # by hand: `name` left out
  s <- sas_session(work = list(have = dom_have))
  s |>
    sas_data_step(
      data = c("a", "b"),
      set = "have",
      \(df) df |> sas_data_output("a", .when = sas_gt(x, 1)) |> sas_data_output()
    )
  expect_identical(sas_work(s)$a$id, c(1, 2, 2, 3, 3))
  expect_identical(sas_work(s)$b$id, c(1, 2, 3))
  # ELSE OUTPUT
  r <- dom_ab("data a b; set have; if x > 1 then output a; else output b; run;")
  expect_identical(r$work$b$id, 1)
})

test_that("a step without sas_data_output() writes every row to every data set", {
  s <- sas_session(work = list(have = dom_have))
  s |>
    sas_data_step(
      data = c("a", "b"),
      set = "have",
      \(df) df |> dplyr::mutate(y = x * 2)
    )
  expect_identical(sas_work(s)$a$y, c(-2, 4, 10))
  expect_identical(sas_work(s)$b, sas_work(s)$a)
  # sas_step() at the end stays allowed
  s |> sas_data_step(data = "c", set = "have", \(df) df |> sas_step())
  expect_identical(sas_work(s)$c$id, c(1, 2, 3))
  # a data set no call writes is empty, with the columns of the step
  s |>
    sas_data_step(data = c("d", "e"), set = "have", \(df) df |> sas_data_output("d"))
  expect_identical(nrow(sas_work(s)$e), 0L)
  expect_identical(names(sas_work(s)$e), c("id", "x"))
})

test_that("KEEP=, DROP= and RENAME= on outputs, and the RENAME statement", {
  dom_ab("data a b(rename = (x = xx) keep = id x); set have; y = 1; run;")
  dom_ab("data a; set have; rename x = xx; if x > 1 then output; y = 2; output; run;")
  # a renamed variable keeps the attributes of its input variable
  pre <- "data h; length c $ 5; input id x c $; label x = 'X lab'; datalines;\n1 -1 a\n2 2 bb\n;\n"
  code <- "data a b(rename = (x = xx c = cc)); set h; if x > 1 then output a; output b; run;"
  r <- sas_run(paste0(pre, code))
  r3 <- sas_run(paste0(pre, code), level = "L3")
  expect_identical(r$work, r3$work)
  expect_identical(r$meta, r3$meta)
  expect_identical(descriptor_value(r$meta$b, "labels", "xx"), "X lab")
  expect_match(dom_script(paste0(pre, code)), 'rename = c(cc = "c", xx = "x")', fixed = TRUE)
  txt <- dom_script("data a b(rename = (x = xx)); set have; run;")
  expect_match(txt, 'rename = list(b = c(xx = "x"))', fixed = TRUE)
  # by hand: c(new = "old"), keep with the old names, attributes too
  s <- sas_session(work = list(have = dom_have))
  s |>
    sas_data_step(
      data = "a",
      set = "have",
      \(df) {
        df |>
          sas_data_output(
            keep = c("id", "x"),
            rename = c(Xnew = "x"),
            attrs = sas_attrs(x = sas_num(label = "X value"))
          )
      }
    )
  expect_identical(names(sas_work(s)$a), c("id", "Xnew"))
  expect_identical(descriptor_value(sas_meta(s)$a, "labels", "xnew"), "X value")
  expect_identical(descriptor_value(sas_meta(s)$a, "disp", "xnew"), "Xnew")
  expect_error(
    s |>
      sas_data_step(data = "a", set = "have", \(df) sas_data_output(df, rename = c(z = "nope"))),
    class = "sasonr_form_mismatch"
  )
})

test_that("rows removed between two calls to one data set fail loud", {
  s <- sas_session(work = list(have = dom_have))
  expect_error(
    s |>
      sas_data_step(
        data = "a",
        set = "have",
        \(df) df |> sas_data_output() |> dplyr::filter(x > 0) |> sas_data_output()
      ),
    class = "sasonr_unsupported"
  )
  # the translator keeps such a step a function of WORK
  txt <- dom_script("data a; set have; output; if x > 1; output; run;")
  expect_match(txt, "a subsetting IF or DELETE between OUTPUT statements", fixed = TRUE)
  dom_ab("data a; set have; output; if x > 1; output; run;")
})

test_that("a step that fails leaves nothing written", {
  s <- sas_session(work = list(have = dom_have, a = data.frame(id = 9)))
  expect_error(
    s |>
      sas_data_step(
        data = c("a", "b"),
        set = "have",
        \(df) {
          df |>
            sas_macro_symputx(m = 1) |>
            sas_data_output("a") |>
            dplyr::mutate(y = stop("boom")) |>
            sas_data_output("b")
        }
      )
  )
  expect_identical(sas_work(s)$a$id, 9)
  expect_null(sas_work(s)$b)
  expect_false("m" %in% tolower(names(sas_macro_vars(s))))
  # the recorder of the failed step is gone
  expect_error(sas_data_output(dom_have, "a"), class = "sasonr_error_outside_step")
})

test_that("the descriptions of a data set agree across its calls", {
  s <- sas_session(work = list(have = dom_have))
  expect_error(
    s |>
      sas_data_step(
        data = "a",
        set = "have",
        \(df) df |> sas_data_output(keep = "id") |> sas_data_output(keep = "x")
      ),
    class = "sasonr_form_mismatch"
  )
  expect_error(
    s |> sas_data_step(data = "a", set = "have", \(df) sas_data_output(df, "zz")),
    class = "sasonr_form_mismatch"
  )
  expect_error(
    s |> sas_data_step(data = "a", set = "have", \(df) sas_data_output(df, keep = 1)),
    class = "sasonr_error"
  )
})

test_that("DOW and BY steps with several OUTPUT statements equal the row path", {
  have <- data.frame(id = c(1, 1, 2), x = c(1, 2, 3))
  dom_ab(
    "data a; set have; by id; if first.id then output; x = x * 10; if last.id then output; run;",
    work = list(have = have)
  )
  dom_ab(
    "data a b; set have; by id; length c $ 3; c = 'ab'; output a; c = 'xyz'; output b; output a; run;",
    work = list(have = have)
  )
})

test_that("RETURN is the ELSE branch of the rest of the step", {
  code <- "data a; set have; if x > 1 then return; y = 1; run;"
  txt <- dom_script(code)
  expect_match(txt, "RETURN as the ELSE branch of the rest of the step", fixed = TRUE)
  expect_false(grepl("function of WORK", txt, fixed = TRUE))
  r <- dom_ab(code)
  # the rows that return are written at the RETURN (implicit output)
  expect_identical(r$work$a$y, c(1, NA, NA))
  r <- dom_ab("data a; set have; if x > 1 then do; y = 2; return; end; y = 1; z = y + x; run;")
  expect_identical(r$work$a$z, c(0, NA, NA))
  dom_ab("data a; set have; y = 1; return; y = 2; length z $ 3; run;")
  r <- dom_ab(
    "data a; set have; if x > 1 then do; y = 2; output; return; end; y = 1; output; run;"
  )
  expect_identical(r$work$a$y, c(1, 2, 2))
  # RETURN in a loop stays row by row
  txt <- dom_script("data a; set have; do i = 1 to 2; if x > i then return; end; run;")
  expect_match(txt, "a row-by-row (L3) step", fixed = TRUE)
})

test_that("the recorder and its merge are linear in calls and rows", {
  skip_if_not_perf()
  run_calls <- function(k) {
    s <- sas_session(work = list(have = dom_have))
    fn <- function(df) {
      for (i in seq_len(k)) {
        df <- sas_data_output(df, "a")
      }
      df
    }
    system.time(sas_data_step(s, data = "a", set = "have", fn))[["elapsed"]]
  }
  run_calls(10)
  t50 <- stats::median(vapply(1:3, function(i) run_calls(50), 0))
  t200 <- stats::median(vapply(1:3, function(i) run_calls(200), 0))
  # linear: about 4 times; quadratic would be 16
  expect_lt(t200 / t50, 8)
  run_rows <- function(n) {
    big <- data.frame(id = seq_len(n), x = as.numeric(seq_len(n)))
    s <- sas_session(work = list(have = big))
    fn <- \(df) df |> sas_data_output(.when = x > 2) |> dplyr::mutate(y = 1) |> sas_data_output()
    system.time(sas_data_step(s, data = "a", set = "have", fn))[["elapsed"]]
  }
  run_rows(1e3)
  t10k <- run_rows(1e4)
  t1m <- run_rows(1e6)
  # 100 times the rows: far below 100^2 (and above the fixed cost)
  expect_lt(t1m / max(t10k, 0.01), 300)
})
