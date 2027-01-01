test_that("macro_static_local extracts params, locals, free variables and writes", {
  d1 <- list(
    name = "mfree",
    params = list(list(name = "x", keyword = FALSE, default = "")),
    body = "%local loc; %let loc = 1; %let gout = %eval(&x + &g); data a; v = &loc; run;"
  )
  s <- macro_static_local(d1, character())
  expect_identical(s$params, "x")
  expect_true("loc" %in% s$local_names)
  expect_identical(s$free_reads, "g")
  expect_identical(s$free_writes, "gout")
  expect_false(s$has_indirect)
  expect_true(s$has_let)
})

test_that("macro_static_local detects interleaving for SYMPUT and INTO writes read by logic", {
  d_sym <- list(
    name = "msym",
    params = list(),
    body = "data _null_; call symputx('n', 5); run; %if &n = 5 %then %let a = 1;"
  )
  s1 <- macro_static_local(d_sym, character())
  expect_identical(s1$step_written, "n")
  expect_true(s1$interleave_local)

  d_only_w <- list(
    name = "mwrite",
    params = list(),
    body = "data _null_; call symputx('n', 5); run; data b; x = 1; run;"
  )
  s2 <- macro_static_local(d_only_w, character())
  expect_false(s2$interleave_local)

  d_sql <- list(
    name = "msql",
    params = list(),
    body = "proc sql; select count(*) into :cnt from a; quit; %let k = &cnt;"
  )
  s3 <- macro_static_local(d_sql, character())
  expect_true("cnt" %in% s3$step_written)
  expect_true(s3$interleave_local)

  d_pure <- list(
    name = "mpure",
    params = list(list(name = "ds", keyword = FALSE, default = "")),
    body = "data o; set &ds; run;"
  )
  s4 <- macro_static_local(d_pure, character())
  expect_false(s4$interleave_local)
  expect_identical(s4$free_reads, character())
})

test_that("macro_static_all merges transitive interleaving via explicit stack and handles cycles", {
  env_m <- new.env(parent = emptyenv())
  env_m[["inner"]] <- list(
    name = "inner",
    params = list(),
    body = "data _null_; call symputx('iv', 1); run; %if &iv = 1 %then %let z = 2;"
  )
  env_m[["outer"]] <- list(
    name = "outer",
    params = list(),
    body = "%inner();"
  )
  env_m[["ca"]] <- list(name = "ca", params = list(), body = "%cb();")
  env_m[["cb"]] <- list(name = "cb", params = list(), body = "%ca();")
  all_s <- macro_static_all(env_m)
  expect_true(all_s[["outer"]]$interleave)
  expect_false(all_s[["ca"]]$interleave)
  expect_setequal(names(all_s), c("ca", "cb", "inner", "outer"))
})

test_that("default translation defers interleaved macros to run-time expansion on s", {
  prog <- paste(
    "%let d1out = 0;",
    "%macro miv;",
    "data _null_; call symputx('d1iv', 4); run;",
    "%if &d1iv = 4 %then %let d1out = 42;",
    "%mend miv;",
    "%miv;",
    "data out_a; v = &d1out; run;",
    sep = "\n"
  )
  tr <- sas_translate(prog)
  sc <- as.character(sas_script(tr))
  expect_true(any(grepl("sas_deferred", sc, fixed = TRUE)))
  expect_true(any(grepl("%miv", sc, fixed = TRUE)))

  r_run <- sas_run(prog)
  expect_identical(r_run$status, "ok")
  env <- new.env(parent = globalenv())
  suppressMessages(eval(parse(text = sc), env))
  expect_identical(sas_macro_vars(env$s)[["d1out"]], r_run$macro_vars[["d1out"]])
  expect_identical(sas_macro_vars(env$s)[["d1out"]], "42")

  # plain template macro without interleaving takes rung 4 session verb
  prog2 <- paste(
    "%macro msq(x); data o; v = &x * &x; run; %mend msq;",
    "%msq(3);",
    sep = "\n"
  )
  s_obj <- sas_script(sas_translate(prog2))
  sc2 <- as.character(s_obj)
  expect_false(any(grepl("an interleaved macro call", sc2, fixed = TRUE)))
  expect_true(any(vapply(s_obj, function(z) identical(z$macro_rung, "rung4"), TRUE)))
  # a macro with macro logic inside its body stays on its own translation path
  prog3 <- paste(
    "%macro mlet(x); %let y = &x + 1; data o2; v = &y; run; %mend mlet;",
    "%mlet(4);",
    sep = "\n"
  )
  sc3 <- as.character(sas_script(sas_translate(prog3)))
  expect_true(any(grepl("sas_data_step", sc3, fixed = TRUE)))
})

test_that("rung 4 session verbs preserve work, attributes, log and trace script", {
  progs <- list(
    positional = paste(
      "%macro mkds(dsname, factor);",
      "data &dsname; a = &factor * 2; b = 'x'; run;",
      "%mend mkds;",
      "%mkds(out_r4, 21);",
      sep = "\n"
    ),
    keyword_default = paste(
      "%macro addk(ds, v=5);",
      "data &ds; y = &v + 1; run;",
      "%mend addk;",
      "%addk(d1, v=8);",
      sep = "\n"
    ),
    proc_step = paste(
      "%macro addm(ds, v);",
      "proc sort data=&ds out=&ds._s; by v; run;",
      "%mend addm;",
      "data srcx; v = 3; run;",
      "%addm(srcx, 9);",
      sep = "\n"
    )
  )
  # same-script comparison on the step nodes (script body ASTs)
  for (nm in names(progs)) {
    p <- progs[[nm]]
    tr <- sas_translate(p)
    sc_obj <- sas_script(tr)
    sc <- as.character(sc_obj)
    expect_true(any(vapply(sc_obj, function(z) identical(z$macro_rung, "rung4"), TRUE)))
    expect_false(any(grepl("idiomatic|faithful", sc)))
    expect_true(max(nchar(sc, type = "width")) <= 80L)

    lines <- sc[!grepl("^#", sc)]
    env_s <- new.env(parent = globalenv())
    eval(parse(text = paste(lines, collapse = "\n")), envir = env_s)
    rr <- sas_run(p)
    w_script <- sasonr::sas_work(env_s$s)
    expect_identical(names(w_script), names(rr$work))
    for (ds in names(rr$work)) {
      expect_equal(w_script[[ds]], rr$work[[ds]])
    }
    log_script <- as.character(sasonr::sas_log(env_s$s))
    log_run <- as.character(rr$log)
    pure_r4 <- any(vapply(
      sc_obj,
      function(z) identical(z$macro_rung_reason, "translated-session-verbs"),
      logical(1L)
    ))
    if (pure_r4) {
      no_echo <- function(x) x[!grepl("^[0-9]+[[:space:]]", x)]
      expect_identical(no_echo(log_script), no_echo(log_run))
    } else {
      expect_identical(log_script, log_run)
    }
    body_ir <- function(txt) {
      txt[-seq_len(match("library(sasonr)", txt) - 1L)]
    }
    expect_identical(
      parse(text = paste(body_ir(sc), collapse = "\n"), keep.source = FALSE),
      parse(
        text = paste(body_ir(as.character(sas_script(rr))), collapse = "\n"),
        keep.source = FALSE
      )
    )
  }
})

test_that("non-eligible calls stay on the baseline path and match sas_run", {
  # two macro calls on the same program line
  p_same_line <- "%macro mk(ds); data &ds; x = 1; run; %mend;\n%mk(a); %mk(b);"
  sc_same <- as.character(sas_script(sas_translate(p_same_line)))
  expect_false(any(grepl("s |> mk(", sc_same, fixed = TRUE)))
  env_s <- new.env(parent = globalenv())
  eval(parse(text = paste(sc_same[!grepl("^#", sc_same)], collapse = "\n")), envir = env_s)
  rr <- sas_run(p_same_line)
  expect_identical(names(sasonr::sas_work(env_s$s)), names(rr$work))

  # argument containing a macro trigger
  p_amp <- "%let nm = z9;\n%macro mk1(ds); data &ds; x = 1; run; %mend;\n%mk1(&nm);"
  sc_amp <- as.character(sas_script(sas_translate(p_amp)))
  expect_false(any(grepl("s |> mk1(", sc_amp, fixed = TRUE)))
  expect_true("z9" %in% names(sas_run(p_amp)$work))

  # rung-5 reason codes stay on metadata, never in code text
  s_obj <- sas_script(sas_translate(p_amp))
  has_r5 <- vapply(s_obj, function(z) !is.null(z$rung5_reason), TRUE)
  expect_true(any(has_r5))
  for (z in s_obj[has_r5]) {
    expect_false(grepl(z$rung5_reason, z$text, fixed = TRUE))
  }
})

test_that("empty positional argument slots stay off rung 4 and match run", {
  p <- paste(
    "%macro em(a, b);",
    "data e1; v = &a + &b; run;",
    "%mend em;",
    "%em(, 5);",
    sep = "\n"
  )
  # omitted value in SAS is empty so a+b yields missing with note; compare run
  sc <- as.character(sas_script(sas_translate(p)))
  expect_false(any(grepl("s |> em(", sc, fixed = TRUE)))
  env_s <- new.env(parent = globalenv())
  eval(parse(text = paste(sc[!grepl("^#", sc)], collapse = "\n")), envir = env_s)
  rr <- sas_run(p)
  expect_identical(sas_work(env_s$s), rr$work)
})
