# A2: callbacks, bridge state, rt_*, options and handles off macro session bag.

a2_moved_keys <- c(
  "exec",
  "on_step_options",
  "on_global_write",
  "executes",
  "on_ds_meta",
  "on_dd_end",
  "on_put",
  "on_mprint",
  "on_mlogic",
  "sql_flush",
  "on_gate0_skip",
  "exist_members",
  "exec_prov",
  "exec_dd",
  "step_opts",
  "rt_vars",
  "rt_prefixes",
  "rt_ctx",
  "rt_amp_mode",
  "rt_let_hit",
  "rt_probes",
  "rt_probe_n",
  "rt_touch_code",
  "rt_touch_line",
  "rt_touch_other",
  "ml_flag",
  "ml_undo",
  "ml_cache",
  "ce_queue",
  "mp_tab",
  "macro_static_locals",
  "macro_static_all_cache",
  "macro_static_version",
  "autocall_loaded",
  "autocall_tried",
  "sysfunc_open",
  "minoperator",
  "mindelimiter",
  "mautosource",
  "mrecall",
  "sasautos",
  "symbolgen",
  "mlogic",
  "mlogicnest"
)

a2_log_text <- function(r) paste(as.character(sas_log(r)), collapse = "\n")

test_that("moved callbacks, rt, bridge, cache and option keys are not on macro env", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  invisible(new_engine(s, "auto", execute = TRUE))
  expect_false("macro" %in% names(s))
  expect_true(S7::S7_inherits(s$symtab, sas_symtab))
  expect_true(S7::S7_inherits(s$macros, sas_macro_registry))
  mp <- MacroProcessor$new(symtab = s$symtab, macros = s$macros)
  fresh_keys <- ls(mp$live, all.names = TRUE)
  expect_identical(intersect(a2_moved_keys, fresh_keys), character())

  prog <- paste(
    "options symbolgen minoperator mlogic mrecall;",
    "data a; x = 1; y = 2; run;",
    "%global gg; %let gg = %sysfunc(exist(work.a));",
    "%macro m_a2(p); %local q; %let q = &p; %do i = 1 %to 2; %let v&i = &i; %end; %mend; %m_a2(5);",
    "proc sql; select count(*) into :cnt from a; quit;",
    "%let hh = %sysfunc(open(work.a)); %put nv=%sysfunc(attrn(&hh, nvars)); %let cl = %sysfunc(close(&hh));",
    "data _null_; call symput('sp1', '9'); run;"
  )
  r <- sas_run(prog, session = s)
  expect_equal(as.numeric(r$work$a$x), 1)
  mp2 <- MacroProcessor$new(symtab = s$symtab, macros = s$macros)
  env_keys <- ls(mp2$live, all.names = TRUE)
  expect_identical(intersect(a2_moved_keys, env_keys), character())
  expect_true(all(
    c("globals", "frames", "auto_unknown", "macros") %in% env_keys
  ))
  expect_identical(symtab_get(s$symtab, "sp1"), "9")
  expect_true("m_a2" %in% names(s$macros@defs))

  # Adapter context held on session rt carried callbacks during run, cleared on leave
  ad <- s$rt$macro_ctx
  expect_true(is.environment(ad))
  expect_null(ad$exec)
  expect_null(ad$on_put)
  expect_null(ad$on_step_options)
  expect_null(ad$exist_members)
  expect_identical(ls(ad$open_handles, all.names = TRUE), character())
  expect_false("macro_ctx" %in% ls(mp$live, all.names = TRUE))
})

test_that("sticky macro options are session-scoped R options with persistence and isolation", {
  withr::local_options(
    list(
      sasonr.symbolgen = FALSE,
      sasonr.minoperator = FALSE,
      sasonr.mindelimiter = " "
    ),
    .local_envir = environment()
  )
  s1 <- sas_session()
  s2 <- sas_session()
  on.exit(
    {
      sas_session_close(s1)
      sas_session_close(s2)
    },
    add = TRUE
  )
  sas_run("options symbolgen;", session = s1)
  expect_true(s1$options$symbolgen)
  expect_false(isTRUE(s2$options$symbolgen))
  # Caller R options are untouched after each submission
  expect_false(isTRUE(getOption("sasonr.symbolgen")))

  r1a <- sas_run("%let v_a2 = abc; %put &v_a2;", session = s1)
  r2a <- sas_run("%let v_a2 = abc; %put &v_a2;", session = s2)
  expect_match(a2_log_text(r1a), "SYMBOLGEN:", fixed = TRUE)
  expect_no_match(a2_log_text(r2a), "SYMBOLGEN:", fixed = TRUE)

  # Cross-submission persistence on s1; s2 still off
  r1b <- sas_run("%let v_a2 = def; %put &v_a2;", session = s1)
  r2b <- sas_run("%let v_a2 = def; %put &v_a2;", session = s2)
  expect_match(a2_log_text(r1b), "SYMBOLGEN:", fixed = TRUE)
  expect_no_match(a2_log_text(r2b), "SYMBOLGEN:", fixed = TRUE)
  expect_false(isTRUE(getOption("sasonr.symbolgen")))

  # s2 turns symbolgen on, s1 turns it off; neither leaks into the other
  sas_run("options symbolgen;", session = s2)
  sas_run("options nosymbolgen;", session = s1)
  r1c <- sas_run("%let v_a2 = ghi; %put &v_a2;", session = s1)
  r2c <- sas_run("%let v_a2 = ghi; %put &v_a2;", session = s2)
  expect_no_match(a2_log_text(r1c), "SYMBOLGEN:", fixed = TRUE)
  expect_match(a2_log_text(r2c), "SYMBOLGEN:", fixed = TRUE)
  expect_false(s1$options$symbolgen)
  expect_true(s2$options$symbolgen)
  expect_false(isTRUE(getOption("sasonr.symbolgen")))
})

test_that("R option reads, standalone session seeding and non-session restoration work", {
  withr::local_options(
    list(
      sasonr.minoperator = FALSE,
      sasonr.mindelimiter = " ",
      sasonr.mautosource = TRUE,
      sasonr.mrecall = FALSE,
      sasonr.sasautos = NULL,
      sasonr.symbolgen = FALSE,
      sasonr.mlogic = FALSE,
      sasonr.mlogicnest = FALSE
    ),
    .local_envir = environment()
  )
  ses <- new_macro_session()
  expect_null(mac_in_opts(ses))
  withr::local_options(
    list(sasonr.minoperator = TRUE, sasonr.mindelimiter = "|"),
    .local_envir = environment()
  )
  expect_identical(mac_in_opts(ses), list(delim = "|"))

  # Standalone R option seeds session values when session is created inside scope
  withr::local_options(sasonr.symbolgen = TRUE, .local_envir = environment())
  s <- sas_session()
  r <- sas_run("%let v_a3 = abc; %put &v_a3;", session = s)
  expect_match(a2_log_text(r), "SYMBOLGEN:", fixed = TRUE)
  sas_session_close(s)

  # Non-session sas_translate and sas_check restore caller R options even if
  # their program sets or clears macro OPTIONS inside them
  withr::local_options(
    list(
      sasonr.symbolgen = FALSE,
      sasonr.minoperator = TRUE,
      sasonr.mrecall = FALSE
    ),
    .local_envir = environment()
  )
  tr <- sas_translate(
    "options nosymbolgen minoperator; %let q1 = 1;",
    work = list()
  )
  expect_s3_class(tr, "sasonr_translation")
  chk <- sas_check("options symbolgen nominoperator; data a; x = 1; run;")
  expect_true(is.data.frame(chk))
  expect_false(isTRUE(getOption("sasonr.symbolgen")))
  expect_true(isTRUE(getOption("sasonr.minoperator")))
  expect_identical(getOption("sasonr.mrecall"), FALSE)
  expect_null(getOption("sasonr.sasautos"))

  # Unset session sasautos (NULL) must also be restored after OPTIONS sets it
  s_sa <- sas_session()
  on.exit(sas_session_close(s_sa), add = TRUE)
  sas_run("options sasautos=(sasautos);", session = s_sa)
  expect_null(getOption("sasonr.sasautos"))
  expect_identical(s_sa$options$sasautos, "sasautos")
  sas_run("data a; x = 1; run;", session = s_sa)
  expect_null(getOption("sasonr.sasautos"))
})

test_that("SYSFUNC OPEN handles close at submission end and session_leave", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  r0 <- sas_run("data a; x = 1; y = 2; run;", session = s)
  expect_equal(nrow(r0$work$a), 1L)

  r1 <- sas_run(
    "%let hh = %sysfunc(open(work.a)); %put hnv=%sysfunc(attrn(&hh, nvars));",
    session = s,
    on_error = "abort"
  )
  expect_match(a2_log_text(r1), "hnv=2", fixed = TRUE)
  h_env <- s$rt$macro_ctx$open_handles
  expect_true(is.environment(h_env))
  # session_leave on submission exit closed every handle in that table
  expect_identical(ls(h_env, all.names = TRUE), character())
  expect_false("sysfunc_open" %in% names(s))

  # A handle number from an earlier submission is no longer open
  expect_error(
    sas_run("%put %sysfunc(attrn(1, nvars));", session = s, on_error = "abort"),
    "invalid data set handle"
  )

  # Within one submission IDs and CLOSE semantics are unchanged; explicit close works
  r2 <- sas_run(
    paste(
      "%let h1 = %sysfunc(open(work.a));",
      "%put id=&h1 nv=%sysfunc(attrn(&h1, nvars));",
      "%let cl = %sysfunc(close(&h1));"
    ),
    session = s,
    on_error = "abort"
  )
  expect_match(a2_log_text(r2), "id=1 nv=2", fixed = TRUE)

  # Direct session_leave also clears a handle table
  ad <- new_macro_ctx()
  s$rt$macro_ctx <- ad
  assign("7", "a", envir = ad$open_handles)
  session_leave(s)
  expect_identical(ls(ad$open_handles, all.names = TRUE), character())
})

test_that("macro catalog and globals persist while rt translation state stays off bag", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_run("%macro mkeep_a2; data cat_keep; x = 42; run; %mend;", session = s)
  sas_macro_let(s, keep_g = "kept")
  r <- sas_run("%mkeep_a2;", session = s)
  expect_equal(as.numeric(r$work$cat_keep$x), 42)
  expect_identical(symtab_get(s$symtab, "keep_g"), "kept")

  # CALL EXECUTE queue drains off macro env and generated step runs
  rc <- sas_run(
    "data _null_; call execute('data ce_gen; x = 5; run;'); run;",
    session = s
  )
  expect_equal(as.numeric(rc$work$ce_gen$x), 5)
  expect_false("ce_queue" %in% names(s))

  # Translation rt_* state works on sas_translate and never touches R options leaks
  w <- list(a = data.frame(x = c(1, 2, 3)))
  tr <- sas_translate(
    "proc sql; select count(*) into :cnt from a; quit; data b; set a; where x <= &cnt; run;",
    work = w
  )
  expect_s3_class(tr, "sasonr_translation")
  expect_true(length(tr$steps) + length(tr$script) > 0)
})

test_that("macro option helpers restore R options in base R without withr", {
  expect_false(grepl(
    "withr",
    paste(deparse(body(macro_session_local_options)), collapse = "\n"),
    fixed = TRUE
  ))
  expect_false(grepl(
    "withr",
    paste(deparse(body(sas_src_resolved)), collapse = "\n"),
    fixed = TRUE
  ))

  old <- options(list(sasonr.symbolgen = FALSE, sasonr.mlogicnest = NULL))
  on.exit(options(old), add = TRUE)
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  s$options$symbolgen <- TRUE
  s$options$mlogicnest <- TRUE

  f_ok <- function() {
    macro_session_local_options(s)
    c(sym = getOption("sasonr.symbolgen"), nest = getOption("sasonr.mlogicnest"))
  }
  inside <- f_ok()
  expect_true(inside[["sym"]])
  expect_true(inside[["nest"]])
  expect_identical(getOption("sasonr.symbolgen"), FALSE)
  expect_null(getOption("sasonr.mlogicnest"))

  f_err <- function() {
    macro_session_local_options(s)
    stop("macro option scope error")
  }
  expect_error(f_err(), "macro option scope error")
  expect_identical(getOption("sasonr.symbolgen"), FALSE)
  expect_null(getOption("sasonr.mlogicnest"))

  old2 <- options(sasonr.sasautos = "custom_dir")
  on.exit(options(old2), add = TRUE)
  s$options$sasautos <- NULL
  f_null <- function() {
    macro_session_local_options(s)
    is.null(getOption("sasonr.sasautos"))
  }
  expect_true(f_null())
  expect_identical(getOption("sasonr.sasautos"), "custom_dir")

  sas_macro_let(s, v_a2r = "42")
  options(sasonr.symbolgen = TRUE)
  src_out <- sas_src_resolved(s, sas_src(1L, "&v_a2r", macro = TRUE))
  expect_true(grepl("42", src_out$text, fixed = TRUE))
  expect_true(isTRUE(getOption("sasonr.symbolgen")))
})
