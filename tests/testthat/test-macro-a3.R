# Phase A3: session boundary values, sas_macro_registry, MacroProcessor,
# sas_macro_expand() and adapter log events.

test_that("sas_macro_registry is an internal S7 value with a name validator", {
  expect_false("sas_macro_registry" %in% getNamespaceExports("sasonr"))
  expect_false("MacroProcessor" %in% getNamespaceExports("sasonr"))
  expect_false("sas_macro_expand" %in% getNamespaceExports("sasonr"))

  reg0 <- sas_macro_registry()
  expect_true(S7::S7_inherits(reg0, sas_macro_registry))
  expect_identical(reg0@defs, list())

  rec <- list(name = "m_one", params = character(), body = "%let a = 1;")
  reg1 <- sas_macro_registry(defs = list(m_one = rec))
  expect_identical(reg1@defs$m_one$body, "%let a = 1;")
  expect_error(sas_macro_registry(defs = list(rec)), "names")
  expect_error(sas_macro_registry(defs = list("x")), "names")
  expect_error(sas_macro_registry(defs = stats::setNames(list(rec), "")), "names")
  expect_error(
    sas_macro_registry(defs = stats::setNames(list(rec, rec), c("a", "a"))),
    "unique"
  )
})

test_that("session holds sas_symtab and sas_macro_registry values, macro field gone", {
  s1 <- sas_session()
  s2 <- sas_session()
  on.exit(
    {
      sas_session_close(s1)
      sas_session_close(s2)
    },
    add = TRUE
  )
  expect_false("macro" %in% names(s1))
  expect_true(all(c("symtab", "macros") %in% ls(s1)))
  expect_true(S7::S7_inherits(s1$symtab, sas_symtab))
  expect_true(S7::S7_inherits(s1$macros, sas_macro_registry))

  # Cross-submission persistence of globals and macro definitions on s1 only
  sas_run(
    "%let persist_g = first; %macro keep_m(p); data cat_persist; v = &p; run; %mend;",
    session = s1
  )
  r2 <- sas_run(
    "%keep_m(42); %put see_g=&persist_g;",
    session = s1
  )
  expect_match(
    paste(as.character(sas_log(r2)), collapse = "\n"),
    "see_g=first",
    fixed = TRUE
  )
  expect_equal(as.numeric(r2$work$cat_persist$v), 42)
  expect_identical(sas_macro_symval(s1, "persist_g"), "first")
  expect_identical(sas_macro_symexist(s1, "persist_g"), 1L)
  expect_true("keep_m" %in% names(s1$macros@defs))

  # s2 shares nothing with s1
  expect_null(symtab_get(s2$symtab, "persist_g"))
  expect_false("keep_m" %in% names(s2$macros@defs))

  # Outside-submission session verbs update the boundary values cleanly
  sas_macro_let(s1, ext_v = "77", persist_g = NULL)
  expect_identical(sas_macro_vars(s1)$ext_v, "77")
  expect_false("persist_g" %in% names(s1$symtab@globals))
  expect_true("sysdate" %in% names(sas_macro_vars(s1, "automatic")))
  sas_macro_symdel(s1, "ext_v")
  expect_null(sas_macro_vars(s1)$ext_v)
  expect_warning(sas_macro_symdel(s1, "ext_v"), "not found")
  expect_no_error(sas_macro_symdel(s1, "ext_v", nowarn = TRUE))

  # session_set_last outside a submission updates SYSLAST on session$symtab
  session_set_last(s1, "abc")
  expect_identical(symtab_get(s1$symtab, "syslast"), sprintf("WORK.%-32s", "ABC"))
})

test_that("MacroProcessor update, next_step and sas_macro_expand return values and events", {
  mp <- MacroProcessor$new()
  expect_true(inherits(mp, "MacroProcessor"))
  expect_true(S7::S7_inherits(mp$symtab, sas_symtab))
  expect_true(S7::S7_inherits(mp$macros, sas_macro_registry))
  mp$update(symputs = list(x = "11"), sqlobs = "2", syserr = "0")
  expect_identical(mv_get(mp$live, "x"), "11")
  expect_identical(mv_get(mp$live, "sqlobs"), "2")

  mp2 <- MacroProcessor$new(text = "%let a = 10; data b; x = 1; run; data c; y = 2; run;")
  st1 <- mp2$next_step()
  expect_true(is.character(st1) && nzchar(st1))
  expect_true(!is.null(st1))
  mp2$update(symputs = list(from_upd = "ok"))
  expect_identical(mv_get(mp2$live, "from_upd"), "ok")
  st2 <- mp2$next_step()
  expect_true(is.null(st2) || (is.character(st2) && nzchar(st2)))

  out <- sas_macro_expand(
    "%let local_new = %upcase(abc); %macro def_e; %let inside_e = 1; %mend;"
  )
  expect_true(is.character(out$text))
  expect_true(S7::S7_inherits(out$symtab, sas_symtab))
  expect_true(S7::S7_inherits(out$macros, sas_macro_registry))
  expect_identical(symtab_get(out$symtab, "local_new"), "ABC")
  expect_true("def_e" %in% names(out$macros@defs))
  expect_true(is.list(out$events))

  out_put <- sas_macro_expand("%put hello from expand;")
  expect_identical(out_put$text, "")
  expect_true(any(vapply(out_put$events, function(ev) identical(ev$kind, "put"), logical(1))))
})

test_that("CALL SYMPUTX interleaves with macro reads across submissions on session values", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  r1 <- sas_run(
    paste(
      "data _null_; call symputx('sym_a', 'val_a'); run;",
      "data in_b; x = 1; output; x = 2; output; run;",
      "proc sql; select count(*) into :nobs_b from in_b; quit;"
    ),
    session = s
  )
  expect_identical(symtab_get(s$symtab, "sym_a"), "val_a")
  expect_identical(trimws(symtab_get(s$symtab, "nobs_b")), "2")
  r2 <- sas_run("%let sym_a = changed; %put sym_a=&sym_a;", session = s)
  expect_identical(symtab_get(s$symtab, "sym_a"), "changed")
  # Local frames do not leak into the boundary value at submission end
  expect_identical(s$symtab@locals, list())
  expect_identical(s$symtab@local_names, character())
  expect_true(is.character(s$symtab@auto_unknown))
  expect_true(is.list(r1$work))
  expect_true(is.list(r2$work))
})
