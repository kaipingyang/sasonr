# INPUTC in a WHERE expression keeps the informat width, not the trimmed
# value.

test_that("INPUTC in WHERE keeps the informat width", {
  withr::local_options(sasonr.strict = FALSE)
  check <- function(value, informat, width = NULL, expected) {
    call <- if (is.null(width)) "inputc(w1, w2)" else "inputc(w1, w2, w3)"
    code <- paste(
      "data w;",
      paste0("  w1 = ", value, ";"),
      paste0("  w2 = ", informat, ";"),
      if (!is.null(width)) paste0("  w3 = ", width, ";"),
      paste0("  __ref = cats(lengthc(", call, ")) || '|' || ", call, " || '|';"),
      "run;",
      "data out;",
      "  set w;",
      paste0("  where cats(lengthc(", call, ")) || '|' || ", call, " || '|' = __ref;"),
      "  r = __ref;",
      "run;",
      sep = "\n"
    )
    res <- sas_run(code)
    expect_identical(res$status, "ok")
    expect_identical(nrow(res$work$out), 1L)
    expect_identical(res$work$out$r, expected)
  }
  check("'abc'", "'$5.'", expected = "5|abc  |")
  check("'abc'", "'$upcase.'", expected = "8|ABC     |")
  check("' '", "'$char.'", 2L, expected = "2|  |")
})

test_that("INPUTC in WHERE drops invalid arguments", {
  withr::local_options(sasonr.strict = FALSE, sasonr.step_notes = TRUE)
  run_case <- function(informat, width, argn) {
    call <- if (is.null(width)) "inputc(w1, w2)" else "inputc(w1, w2, w3)"
    code <- paste(
      "data w;",
      "  w1 = 'abcdef';",
      paste0("  w2 = ", informat, ";"),
      if (!is.null(width)) paste0("  w3 = ", width, ";"),
      paste0("  __ref = cats(lengthc(", call, ")) || '|' || ", call, " || '|';"),
      "run;",
      "data out;",
      "  set w;",
      paste0("  where cats(lengthc(", call, ")) || '|' || ", call, " || '|' = __ref;"),
      "run;",
      sep = "\n"
    )
    res <- sas_run(code)
    expect_identical(res$status, "ok")
    expect_identical(nrow(res$work$out), 0L)
    expect_true(any(grepl(paste("Argument", argn, "to function INPUTC"), res$log)))
    out_start <- grep("data out;", res$log)[1]
    expect_true(any(grepl(
      paste("Argument", argn, "to function INPUTC"),
      res$log[seq_len(out_start - 1L)]
    )))
    expect_false(any(grepl(
      "Argument .* to function INPUTC",
      res$log[seq_along(res$log) > out_start]
    )))
    echo <- grep("WHERE __ref=", res$log, value = TRUE)
    expect_true(length(echo) >= 1L)
    expect_true(any(grepl("INPUTC\\(w1, w2", echo)))
  }
  run_case("'$nosuch.'", NULL, 2L)
  run_case("'xyz'", 2, 2L)
  run_case("'$char.'", 0, 3L)
  run_case("'$char.'", -0, 3L)
  run_case("'$char.'", -2.5, 3L)
  run_case("'$char.'", 0.5, 3L)
  run_case("'$char.'", 1e-300, 3L)
})
