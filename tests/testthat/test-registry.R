# Feature registries (inst/registry/) and strict mode (options(sasonr.strict)).

test_that("the feature registries give every feature a known status", {
  fn <- sas_feature_registry("functions")
  fm <- sas_feature_registry("formats")
  skip_if(nrow(fn) == 0, "registry not built")
  all_st <- c("supported", "partial", "not_comparable", "approximate", "mismatch", "unsupported")
  expect_true(all(fn$status %in% all_st))
  expect_true(all(fm$status %in% all_st))
  # every exported sas_fn_* function except the runtime of language constructs has a registry entry
  ns <- getNamespaceExports("sasonr.functions")
  # replacement forms (`sas_fn_substr<-`) share the registry row of their function
  f <- sub("^sas_fn_", "", grep("^sas_fn_[a-z0-9_]+$", ns, value = TRUE))
  # LAG and DIF are registered for their whole-vector form (sas_fn_lag/sas_fn_dif);
  # the per-call queues of a DATA step are checked by the analyzer
  f <- setdiff(f, c(sasonr.functions:::construct_fns, "monotonic"))
  expect_setequal(toupper(f), fn$name)
})

test_that("sasonr.strict: approximate and unsupported features fail loud by default", {
  fn <- sas_feature_registry("functions")
  skip_if(nrow(fn) == 0, "registry not built")
  ap <- fn$name[fn$status == "approximate"][1]
  skip_if(is.na(ap), "no approximate function")
  expect_identical(sasonr.functions:::feature_status("function", ap), "approximate")
  withr::with_options(list(sasonr.strict = NULL), {
    e <- expect_error(
      sasonr.functions:::feature_check("function", ap, 3),
      class = "sasonr_strict_error"
    )
    expect_s3_class(e, "sasonr_unsupported")
    expect_identical(e$name, toupper(ap))
    expect_identical(e$status, "approximate")
    expect_match(conditionMessage(e), "approximate", fixed = TRUE)
    expect_match(conditionMessage(e), "options(sasonr.strict = FALSE)", fixed = TRUE)
    expect_match(conditionMessage(e), "(SAS line 3)", fixed = TRUE)
  })
  withr::with_options(list(sasonr.strict = TRUE), {
    expect_error(sasonr.functions:::feature_check("function", ap), class = "sasonr_strict_error")
    expect_error(
      sasonr.functions:::feature_check("function", "no_such_function"),
      class = "sasonr_strict_error"
    )
  })
  withr::with_options(list(sasonr.strict = FALSE), {
    expect_warning(
      sasonr.functions:::feature_check("function", ap),
      class = "sasonr_strict_warning"
    )
  })
  # supported, partial and clock-dependent features always run
  for (st in c("supported", "partial", "not_comparable")) {
    nm <- fn$name[fn$status == st][1]
    if (is.na(nm)) {
      next
    }
    withr::with_options(
      list(sasonr.strict = TRUE),
      expect_silent(sasonr.functions:::feature_check("function", nm))
    )
  }
  fm <- sas_feature_registry("formats")
  uv <- fm[fm$status == "unsupported" & fm$kind == "format", , drop = FALSE]
  if (nrow(uv)) {
    withr::with_options(list(sasonr.strict = NULL), {
      expect_error(
        sasonr.functions:::feature_check("format", uv$name[1]),
        class = "sasonr_strict_error"
      )
    })
  }
  expect_identical(
    sasonr.functions:::fmt_registry_name(sasonr.functions:::sas_fmt_text("8.2")),
    "w.d"
  )
  expect_identical(
    sasonr.functions:::fmt_registry_name(sasonr.functions:::sas_fmt_text("$char5.")),
    "$CHAR"
  )
})

test_that("sasonr.strict applies to the DATA step, PROC SQL and %SYSFUNC", {
  fn <- sas_feature_registry("functions")
  skip_if(!"EXP" %in% fn$name[fn$status == "approximate"], "EXP is not approximate")
  withr::with_options(list(sasonr.strict = NULL), {
    expect_error(sas_run("data a; y = exp(1); run;"), class = "sasonr_strict_error")
    expect_error(
      sas_run(
        "data one; x = 1; run;\nproc sql; create table b as select exp(x) as y from one; quit;"
      ),
      class = "sasonr_strict_error"
    )
    expect_error(sas_run("%put %sysfunc(exp(1));"), class = "sasonr_strict_error")
  })
  withr::with_options(list(sasonr.strict = FALSE), {
    res <- withCallingHandlers(
      sas_run("data a; y = exp(1); run;"),
      sasonr_strict_warning = function(w) invokeRestart("muffleWarning")
    )
    expect_identical(res$work$a$y, exp(1))
    expect_warning(sas_run("data a; y = exp(1); run;"), class = "sasonr_strict_warning")
  })
})

test_that("a function without a proven WHERE context warns and runs when strict is FALSE", {
  expect_false(sasonr.functions:::feature_where_forbidden("ANYALNUM"))
  expect_false(sasonr.functions:::feature_where_forbidden("SUBSTR"))
  expect_false(sasonr.functions:::feature_where_forbidden("PUT"))
  expect_false(sasonr.functions:::feature_where_forbidden("SUBSTRN"))
  expect_false(sasonr.functions:::feature_where_forbidden("LAG"))
  expect_false(sasonr.functions:::feature_where_forbidden("DIF"))
  withr::with_options(list(sasonr.strict = TRUE), {
    expect_error(
      sas_run("data a; x = 'abc'; run;\ndata b; set a; where scan(x, 1) = 'abc'; run;"),
      class = "sasonr_strict_error"
    )
  })
  withr::with_options(list(sasonr.strict = FALSE), {
    expect_warning(
      res <- sas_run(
        "data a; x = 'abc'; run;\ndata b; set a; where scan(x, 1) = 'abc'; run;"
      ),
      class = "sasonr_strict_warning"
    )
    expect_identical(nrow(res$work$b), 1L)
    expect_warning(
      res <- sas_run(
        "data a; x = 'abc'; run;\ndata b; set a; where substr(x, 1, 2) = 'ab'; run;"
      ),
      class = "sasonr_strict_warning"
    )
    expect_identical(nrow(res$work$b), 1L)
    expect_warning(
      sas_run("data a; x = 1; run;\ndata b; set a; where dif(x) = 0; run;"),
      class = "sasonr_strict_warning"
    )
    expect_warning(
      sas_run("data a; x = 1; run;\ndata b; set a; where lag(x) = 0; run;"),
      class = "sasonr_strict_warning"
    )
    expect_error(
      suppressWarnings(sas_run(
        "data a; x = 'a1!'; s = 1e300; run;\ndata b; set a; where anyalnum(x, s); run;"
      )),
      class = "sasonr_unsupported"
    )
  })
})

test_that("an execution-time ERROR that stops a one-observation step keeps the data set", {
  res <- withr::with_options(
    list(sasonr.step_notes = TRUE),
    sas_run("data a; r = symget(''); run;", on_error = "sas")
  )
  expect_equal(nrow(res$work$a), 1L)
  expect_true(any(startsWith(msgs(res), "WARNING: The data set WORK.A may be incomplete.")))
  expect_false(any(startsWith(msgs(res), "NOTE: The data set WORK.A has")))
  expect_error(
    sas_run("data a; do i = 1 to 2; r = symget(''); output; end; run;"),
    class = "sasonr_unsupported"
  )
})

test_that("fail-loud conditions carry their classes and fields but no backtrace", {
  deep <- function(n) if (n > 0) deep(n - 1) else abort_unsupported("x", 3)
  e <- tryCatch(deep(30), error = identity)
  expect_s3_class(e, "sasonr_unsupported")
  expect_s3_class(e, "sasonr_error")
  expect_identical(conditionMessage(e), "Unsupported: x (SAS line 3)")
  expect_identical(e$sas_line, 3)
  expect_null(e$trace)
  expect_null(conditionCall(e))
  g <- tryCatch(strict_gate("feat why", 4, fields = list(a = 1)), error = identity)
  expect_s3_class(g, "sasonr_strict_error")
  expect_identical(g$a, 1)
  expect_null(g$trace)
})

test_that("fail-loud conditions are cheap to build", {
  skip_if_not_perf()
  deep <- function(n) if (n > 0) deep(n - 1) else abort_unsupported("x", 3)
  t <- system.time(
    for (i in 1:10000) {
      tryCatch(deep(20), sasonr_unsupported = function(e) NULL)
    }
  )[["elapsed"]]
  # (with a captured backtrace the loop takes about a minute; the margin
  # leaves room for a loaded machine)
  expect_lt(t, 15)
})

test_that("the macro function mapping table covers the built-in macro functions", {
  f <- system.file("registry", "macro_functions.csv", package = "sasonr")
  expect_true(nzchar(f) && file.exists(f))
  mf <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character")
  expect_identical(names(mf), c("name", "kind", "r", "status"))
  expect_setequal(mf$name, toupper(sasonr:::mac_builtin_functions))
  expect_true(all(mf$kind %in% c("function", "autocall")))
  expect_true(all(mf$status %in% c("supported", "unsupported", "draft")))
  expect_true(all(nzchar(mf$r)))
  # draft: the R function the row names does not exist yet
  expect_true(any(mf$status == "draft"))
  expect_true(all(mf$status[mf$r == "sas_macro_eval()"] == "draft"))
  expect_true(all(mf$status[mf$name == "UPCASE"] == "supported"))
})
