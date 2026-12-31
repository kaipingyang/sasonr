# The two forms of PROC TRANSPOSE (spec 12 step 4): the procedure on a data
# frame and the step in a session.

tf_prog <- paste0(
  "data labs;\n  length param $ 4 pname $ 12;\n  input subj $ visit param $ pname $ aval trt $;\n",
  "  label aval = 'Analysis value';\n  format aval 6.1;\n  datalines;\n",
  "S01 1 ALT Alanine 25 A\nS01 1 AST Aspartate 22 A\nS01 2 ALT Alanine 28 A\n",
  "S02 1 ALT Alanine 31 B\nS02 1 AST Aspartate 30 B\nS02 2 ALT Alanine . B\n;\nrun;\n"
)
tf_labs <- data.frame(
  subj = c("S01", "S01", "S02", "S02"),
  param = c("ALT", "AST", "ALT", "AST"),
  pname = c("Alanine", "Aspartate", "Alanine", "Aspartate"),
  aval = c(25, 22, 31, 30)
)

tf_session <- function() {
  s <- sas_session()
  invisible(sas_run(tf_prog, session = s))
  s
}

tf_snapshot <- function(s, member) {
  sasonr:::meta_to_columns(tibble::as_tibble(get(member, envir = s$work)), s$meta[[member]])
}

# The step form against the same step of a program: WORK, metadata, listing,
# log and the automatic macro variables.
tf_expect_same_step <- function(call, text) {
  s1 <- tf_session()
  called <- 0L
  orig <- sasonr:::proc_form_of_step
  testthat::local_mocked_bindings(
    proc_form_of_step = function(...) {
      called <<- called + 1L
      orig(...)
    },
    .package = "sasonr"
  )
  rlang::inject(sas_proc_step(s1, !!call, .sas_src = sas_src(20:23, text)))
  expect_identical(called, 1L)
  s2 <- tf_session()
  invisible(sas_run(paste0(tf_prog, text), session = s2))
  expect_identical(sas_work(s1, trim = FALSE), sas_work(s2, trim = FALSE))
  expect_identical(sas_meta(s1), sas_meta(s2))
  expect_identical(sas_ods_listing(s1), sas_ods_listing(s2))
  l1 <- as.character(sas_log(s1, echo = FALSE))
  expect_identical(l1, tail(as.character(sas_log(s2, echo = FALSE)), length(l1)))
  expect_identical(
    sas_macro_vars(s1, "automatic")[c("syslast", "syserr")],
    sas_macro_vars(s2, "automatic")[c("syslast", "syserr")]
  )
  invisible(list(s1 = s1, s2 = s2))
}

test_that("BY, ID and VAR: the step's products equal the program's, and the procedure's", {
  text <- "proc transpose data=labs out=wide;\n  by subj visit;\n  id param;\n  var aval;\nrun;"
  r <- tf_expect_same_step(
    quote(sas_proc_transpose(
      data = "labs",
      out = "wide",
      by = c(subj, visit),
      id = param,
      var = aval
    )),
    text
  )
  w <- sas_work(r$s1)$wide
  expect_named(w, c("subj", "visit", "_NAME_", "_LABEL_", "ALT", "AST"))
  expect_identical(w$ALT, c(25, 28, 31, NA))
  expect_length(sas_ods_listing(r$s1), 0L)
  # the procedure on the snapshot: the OUT= data set as the merge stores it
  s0 <- tf_session()
  res <- tf_snapshot(s0, "labs") |>
    sas_proc_transpose(
      out = "wide",
      by = c(subj, visit),
      id = param,
      var = aval,
      .settings = session_settings(s0)
    )
  work <- new.env()
  expect_identical(
    sasonr:::sas_rt_store(work, res$out),
    list(wide = sas_meta(r$s1)$wide)
  )
  expect_identical(get("wide", envir = work), get("wide", envir = r$s1$work))
  expect_identical(res$obs, list(read = 6L, used = 6L, excluded = 0L))
  o <- res@out[[1]]
  expect_identical(o, res@out$wide)
  expect_null(attr(o$ALT, "label"))
  expect_identical(attr(o[["_NAME_"]], "label"), "NAME OF FORMER VARIABLE")
  expect_identical(attr(o[["_LABEL_"]], "label"), "LABEL OF FORMER VARIABLE")
  # no ODS table, no listing: the data are in res@out
  expect_length(res$tables, 0L)
  expect_length(sas_ods_listing(res), 0L)
  expect_error(tibble::as_tibble(res), "@out", fixed = TRUE)
  expect_output(print(res), "Output data sets.*WIDE: 4 obs, 6 vars")
  # titles of the settings head no listing
  res_t <- tf_snapshot(s0, "labs") |>
    sas_proc_transpose(out = "w", var = aval, .settings = sas_settings(titles = "T"))
  expect_length(sas_ods_listing(res_t), 0L)
})

test_that("PREFIX=, SUFFIX=, NAME=, LABEL=, IDLABEL, COPY and LET in both forms", {
  tf_expect_same_step(
    quote(sas_proc_transpose(
      data = "labs",
      out = "w1",
      options = sas_transpose_options(prefix = "v_", suffix = "_x", name = "src", label = "lab"),
      by = subj,
      var = aval
    )),
    "proc transpose data=labs out=w1 prefix=v_ suffix=_x name=src label=lab;\n  by subj;\n  var aval;\nrun;"
  )
  r <- tf_expect_same_step(
    quote(sas_proc_transpose(
      data = "labs",
      out = "w2",
      options = list(delimiter = "_"),
      by = subj,
      id = c(param, visit),
      idlabel = pname,
      var = aval,
      label = c(aval = "Value")
    )),
    "proc transpose data=labs out=w2 delimiter=_;\n  by subj;\n  id param visit;\n  idlabel pname;\n  var aval;\n  label aval = 'Value';\nrun;"
  )
  expect_identical(descriptor_value(sas_meta(r$s1)$w2, "labels", "alt_1"), "Alanine")
  expect_identical(sas_work(r$s1)$w2[["_LABEL_"]], c("Value", "Value"))
  r <- tf_expect_same_step(
    quote(sas_proc_transpose(
      data = "labs",
      out = "w3",
      by = subj,
      var = aval,
      copy = trt
    )),
    "proc transpose data=labs out=w3;\n  by subj;\n  var aval;\n  copy trt;\nrun;"
  )
  expect_identical(sas_work(r$s1)$w3$trt, c("A", "A", "A", "B", "B", "B"))
  # LET: the WARNING of the duplicate ID value in the log and the result
  r <- tf_expect_same_step(
    quote(sas_proc_transpose(
      data = "labs",
      out = "w4",
      options = sas_transpose_options(let = TRUE),
      by = subj,
      id = param,
      var = aval
    )),
    "proc transpose data=labs out=w4 let;\n  by subj;\n  id param;\n  var aval;\nrun;"
  )
  expect_true(any(grepl("WARNING: The ID value \"ALT\" occurs twice", sas_log(r$s1))))
  res <- data.frame(param = c("ALT", "ALT"), aval = c(25, 28)) |>
    sas_proc_transpose(
      out = "w",
      options = sas_transpose_options(let = TRUE),
      id = param,
      var = aval
    )
  expect_identical(as.vector(res@out[[1]]$ALT), 28)
  expect_match(as.character(sas_log(res)), "occurs twice in the input data set", fixed = TRUE)
  # without LET a duplicate ID value is an ERROR
  expect_error(
    data.frame(param = c("ALT", "ALT"), aval = c(25, 28)) |>
      sas_proc_transpose(out = "w", id = param, var = aval),
    class = "sasonr_runtime_error"
  )
})

test_that("WHERE and data set options in both forms", {
  tf_expect_same_step(
    quote(sas_proc_transpose(
      data = sas_dataset("labs", where = sas_expr("visit = 1")),
      out = "w",
      by = subj,
      id = param,
      var = aval
    )),
    "proc transpose data=labs(where=(visit = 1)) out=w;\n  by subj;\n  id param;\n  var aval;\nrun;"
  )
  tf_expect_same_step(
    quote(sas_proc_transpose(
      data = "labs",
      out = sas_dataset("w", drop = "_name_"),
      by = subj,
      id = visit,
      var = aval,
      where = sas_expr("param = 'ALT'")
    )),
    "proc transpose data=labs out=w(drop=_name_);\n  by subj;\n  id visit;\n  var aval;\n  where param = 'ALT';\nrun;"
  )
  res <- tf_labs |>
    sas_proc_transpose(
      out = "w",
      by = subj,
      id = param,
      var = aval,
      where = sas_expr("param = 'AST'")
    )
  expect_identical(res$obs, list(read = 4L, used = 2L, excluded = 2L))
  expect_identical(as.vector(res@out[[1]]$AST), c(22, 30))
})

test_that("the R call of a program step is the step form, and it runs as the program", {
  prog <- paste0(
    tf_prog,
    "proc transpose data=labs out=w prefix=v_ name=src let;\n  by subj;\n  var aval;\nrun;\n",
    "proc transpose data=labs out=w2;\n  by subj;\n  id param visit;\n  var aval;\nrun;\n"
  )
  txt <- script_flat(sas_script(sas_translate(prog)))
  expect_true(any(grepl(
    "s |> sas_proc_step(sas_proc_transpose(data = \"labs\", out = \"w\"",
    txt,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "sas_transpose_options(prefix = \"v_\", name = \"src\", let = TRUE)",
    txt,
    fixed = TRUE
  )))
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = txt), env))
  s1 <- sas_session()
  invisible(sas_run(prog, session = s1))
  expect_identical(sas_work(env$s, trim = FALSE), sas_work(s1, trim = FALSE))
  expect_identical(sas_meta(env$s), sas_meta(s1))
  # the round trip of the parsed step
  step <- sas_parse(
    "proc transpose data=t out=o prefix=c suffix=s delimiter=_ name=n label=l let noprint; by g; id i; var x; run;"
  )$steps[[1]]
  call <- sasonr:::proc_call_of_ir(step)
  expect_identical(
    rlang::call_args(rlang::call_args(call)[[2]])$options,
    quote(sas_transpose_options(
      prefix = "c",
      suffix = "s",
      delimiter = "_",
      name = "n",
      label = "l",
      let = TRUE,
      noprint = TRUE
    ))
  )
  expect_identical(
    sasonr:::proc_ir_core(sasonr:::proc_ir_of_call(call, 1L)),
    sasonr:::proc_ir_core(step)
  )
})

test_that("sas_transpose_options() has the options of the PROC TRANSPOSE option parser", {
  expect_identical(
    names(formals(sas_transpose_options)),
    names(sasonr:::proc_option_types$transpose)
  )
  o <- sas_transpose_options(prefix = "v_", let = TRUE)
  expect_s3_class(o, "sasonr_proc_options")
  expect_identical(unclass(o)[c("prefix", "let")], list(prefix = "v_", let = TRUE))
  expect_output(print(o), "PROC TRANSPOSE options")
  expect_error(sas_transpose_options(indb = "x"))
  expect_error(sas_transpose_options(let = "yes"), "TRUE or FALSE")
  expect_error(sas_transpose_options(prefix = 1), "one string")
  expect_error(
    sas_proc_transpose(tf_labs, out = "w", options = list(indb = "x"), var = aval),
    "Unknown option of PROC TRANSPOSE"
  )
  expect_error(
    sas_proc_transpose(tf_labs, out = "w", options = sas_means_options(nway = TRUE), var = aval),
    "sas_transpose_options"
  )
  a <- tf_labs |>
    sas_proc_transpose(out = "w", options = list(prefix = "v"), by = subj, var = aval)
  b <- tf_labs |>
    sas_proc_transpose(
      out = "w",
      options = sas_transpose_options(prefix = "v"),
      by = subj,
      var = aval
    )
  expect_identical(a@out[[1]], b@out[[1]])
  expect_named(a@out[[1]], c("subj", "_NAME_", "v1", "v2"))
})

test_that("errors name the arguments of sas_proc_transpose(); unimplemented parts fail loud", {
  expect_error(
    sas_proc_transpose(tf_labs, out = "w", prefix = "v", var = aval),
    "`prefix` is an option of the PROC statement"
  )
  expect_error(
    sas_proc_transpose(tf_labs, out = "w", label_opt = "l", var = aval),
    "Unknown argument of `sas_proc_transpose\\(\\)`: `label_opt`"
  )
  expect_error(
    sas_proc_transpose(tf_labs, out = "w", stats = c(n), var = aval),
    "Unknown argument of `sas_proc_transpose\\(\\)`: `stats`"
  )
  expect_error(sas_proc_transpose("labs", out = "w", var = aval), "must be a data frame")
  expect_error(sas_proc_transpose(tf_labs, out = tf_labs, var = aval), "names an output data set")
  expect_error(
    sas_proc_transpose(tf_labs, out = "w", var = aval, where = "aval > 0"),
    "plain string"
  )
  expect_error(
    sas_proc_transpose(tf_labs, out = "w", var = aval, .settings = list()),
    class = "sasonr_error"
  )
  s <- sas_session(work = list(labs = tf_labs))
  expect_error(
    sas_proc_step(s, sas_proc_transpose(data = tf_labs, out = "w", var = aval)),
    "names a data set of the session"
  )
  expect_error(
    sas_proc_step(
      s,
      sas_proc_transpose(data = "labs", out = "w", var = aval, .settings = sas_settings())
    ),
    "given by `sas_proc_step\\(\\)`"
  )
  # no OUT= (the DATAn name), a missing ID value
  expect_error(sas_proc_transpose(tf_labs, var = aval), class = "sasonr_unsupported")
  expect_error(
    data.frame(id = c("a", NA), x = c(1, 2)) |> sas_proc_transpose(out = "w", id = id, var = x),
    class = "sasonr_unsupported"
  )
  expect_error(
    sas_proc_step(s, sas_proc_transpose(data = "labs", var = aval)),
    class = "sasonr_unsupported"
  )
})

test_that("the result: call, log, glance", {
  r <- tf_labs |> sas_proc_transpose(out = "w", by = subj, var = aval)
  expect_identical(
    r$call,
    quote(sas_proc_transpose(data = tf_labs, by = subj, var = aval, out = "w"))
  )
  expect_s3_class(sas_log(r), "sasonr_log")
  expect_length(sas_log(r), 0L)
  withr::local_options(sasonr.print = "listing")
  expect_output(
    print(r),
    "^<sasonr procedure result: 0 ODS tables, 1 output data set \\(W\\)"
  )
  skip_if_not_installed("generics")
  g <- generics::glance(r)
  expect_identical(g$procedure, "TRANSPOSE")
  expect_identical(c(g$obs_read, g$obs_used, g$tables, g$output_data_sets), c(4L, 4L, 0L, 1L))
})

test_that("the registry entry of PROC TRANSPOSE and its translation", {
  expect_true(sasonr:::proc_has_form("transpose"))
  expect_true(is.function(sasonr:::proc_form_entry("transpose")$step_spec))
  expect_identical(sasonr:::proc_api_spec$transpose$options_fn, "sas_transpose_options")
  expect_identical(sasonr:::proc_form_ds("transpose"), list(input = "data", output = "out"))
  st <- sas_session(work = list(t = data.frame(x = c(1, 2))))
  step <- sas_parse("proc transpose data=t out=o; var x; run;")$steps[[1]]
  tr <- sasonr:::translate_proc(step, st$meta, NULL)
  expect_true(tr$merge)
  expect_identical(tr$outputs, "o")
  expect_identical(tr$reasons, "PROC TRANSPOSE")
  expect_match(sasonr:::step_lay_out(tr)$code, "\\.r <- sas_rt_proc\\(\\s*\"transpose\"")
  expect_false(grepl("sas_rt_store", sasonr:::step_lay_out(tr)$code, fixed = TRUE))
})

test_that("options = NULL is the default, as in sas_proc_means()", {
  expect_null(formals(sas_proc_transpose)$options)
  expect_null(formals(sas_proc_transpose)$out)
})
