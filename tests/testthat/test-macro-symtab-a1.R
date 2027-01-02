# Internal sas_symtab boundary value and live in-place helpers (Phase A1).

symtab_a1_frame <- function(name, vals = list(), computed_goto = FALSE) {
  e <- new.env(parent = emptyenv())
  for (nm in names(vals)) {
    assign(nm, vals[[nm]], envir = e)
  }
  list(name = name, vars = e, computed_goto = computed_goto)
}

test_that("sas_symtab defaults and valid properties pass and stays internal", {
  st <- sas_symtab()
  expect_true(S7::S7_inherits(st, sas_symtab))
  expect_identical(st@globals, character())
  expect_identical(st@locals, list())
  expect_identical(st@local_names, character())
  expect_identical(st@computed_goto, logical())
  expect_identical(st@auto_unknown, character())

  st2 <- sas_symtab(
    globals = c(a = "1", b = "x"),
    locals = list(c(a = "inner"), character()),
    local_names = c("m_outer", "m_inner"),
    computed_goto = c(FALSE, TRUE),
    auto_unknown = c(sysinfo = "a reason")
  )
  expect_identical(st2@locals[[1L]][["a"]], "inner")
  expect_silent(sas_symtab(globals = c(a = "")))
  expect_false("sas_symtab" %in% getNamespaceExports("sasonr"))
})

test_that("sas_symtab validator rejects bad names, values and parallel shapes", {
  # Upper-case names are rejected, never silently lower-cased
  expect_error(sas_symtab(globals = c(A = "1")), "lower")
  expect_error(
    sas_symtab(locals = list(c(X = "1")), local_names = "m", computed_goto = FALSE),
    "lower"
  )
  expect_error(sas_symtab(auto_unknown = c(SYSINFO = "why")), "lower")
  # Invalid, unnamed and duplicate names
  for (bad in c("1a", "a-b", paste0("a", strrep("b", 32L)))) {
    expect_error(sas_symtab(globals = stats::setNames("1", bad)), "valid")
  }
  expect_error(sas_symtab(globals = c("a", "b")), "names")
  expect_error(sas_symtab(globals = c(x = "1", "2")), "names")
  expect_error(sas_symtab(globals = c(a = "1", a = "2")), "unique")
  # NA values
  expect_error(sas_symtab(globals = c(a = NA_character_)), "NA")
  expect_error(
    sas_symtab(locals = list(c(a = NA_character_)), local_names = "m", computed_goto = FALSE),
    "NA"
  )
  expect_error(sas_symtab(auto_unknown = c(sysinfo = NA_character_)), "NA")
  expect_error(
    sas_symtab(locals = list(c(a = "1")), local_names = "m", computed_goto = NA),
    "NA"
  )
  # Locals element must be a character vector, not a numeric vector
  expect_error(
    sas_symtab(locals = list(1L), local_names = "m", computed_goto = FALSE),
    "character vector"
  )
  # Parallel lengths of locals, local_names and computed_goto
  expect_error(sas_symtab(locals = list(c(a = "1"))), "parallel")
  expect_error(
    sas_symtab(locals = list(c(a = "1")), local_names = c("m1", "m2"), computed_goto = TRUE),
    "parallel"
  )
  # S7 property class checks still apply
  expect_error(sas_symtab(globals = list(a = "1")))
  expect_error(sas_symtab(locals = "not list"))
})

test_that("snapshot and in-place restore round-trip without replacing envs", {
  ses <- new_macro_session()
  mv_global_set(ses, "ga", "10")
  mac_auto_unknown(ses, "syslibrc", "a libname change")
  ses$frames <- list(
    symtab_a1_frame("outer", list(x = "outerx", only_o = "o"), FALSE),
    symtab_a1_frame("inner", list(x = "innerx"), TRUE)
  )
  st <- mv_symtab_snapshot(ses)
  expect_true(S7::S7_inherits(st, sas_symtab))
  expect_identical(st@local_names, c("outer", "inner"))
  expect_identical(st@computed_goto, c(FALSE, TRUE))
  expect_identical(st@locals[[2L]], c(x = "innerx"))
  expect_identical(st@globals[["ga"]], "10")
  expect_identical(st@auto_unknown[["syslibrc"]], "a libname change")
  expect_identical(st@auto_unknown[["sysinfo"]], "the start of the session")

  ses2 <- new_macro_session()
  ses2$frames <- list(
    symtab_a1_frame("outer", list(other = "old"), FALSE),
    symtab_a1_frame("inner", list(), TRUE)
  )
  g_env <- ses2$globals
  v1_env <- ses2$frames[[1L]]$vars
  v2_env <- ses2$frames[[2L]]$vars
  mv_symtab_restore(ses2, st)
  expect_identical(ses2$globals, g_env)
  expect_identical(ses2$frames[[1L]]$vars, v1_env)
  expect_identical(ses2$frames[[2L]]$vars, v2_env)
  expect_identical(mv_symtab_snapshot(ses2), st)
  fr1 <- ses2$frames[[1L]]
  mv_symtab_restore(ses2, st)
  expect_identical(ses2$frames[[1L]], fr1)

  orig_g <- st@globals
  st2 <- S7::set_props(st, globals = c(z = "9"))
  expect_identical(st@globals, orig_g)
  expect_identical(st2@globals, c(z = "9"))

  expect_error(mv_symtab_restore(new_macro_session(), st), "match")
  expect_error(mv_symtab_restore(ses, list()), "sas_symtab")
})

test_that("live mv_* lookup and write rules match scope order and hooks", {
  ses <- new_macro_session()
  mv_global_set(ses, "x", "gx")
  mv_global_set(ses, "ga", "10")
  ses$frames <- list(
    symtab_a1_frame("outer", list(x = "ox", y = "oy"), FALSE),
    symtab_a1_frame("inner", list(x = "ix"), FALSE)
  )
  expect_identical(mv_find(ses, "x"), ses$frames[[2L]]$vars)
  expect_identical(mv_find(ses, "y"), ses$frames[[1L]]$vars)
  expect_identical(mv_find(ses, "ga"), ses$globals)
  expect_null(mv_find(ses, "absent"))

  n_touch <- 0L
  ad <- mac_ctx()
  old_gw <- ad$on_global_write
  on.exit(ad$on_global_write <- old_gw, add = TRUE)
  ad$on_global_write <- function(nm) {
    n_touch <<- n_touch + 1L
  }
  mv_let(ses, "x", "new_inner", "%LET")
  expect_identical(mv_get(ses, "x"), "new_inner")
  expect_equal(n_touch, 0L)
  mv_let(ses, "ga", "11", "%LET")
  expect_identical(mv_get(ses, "ga"), "11")
  expect_equal(n_touch, 1L)
  mv_let(ses, "gb", "12", "INTO")
  expect_equal(n_touch, 1L)
  expect_identical(mv_get(ses, "gb"), "12")
  mv_global_set(ses, "gc", "13")
  expect_equal(n_touch, 1L)

  mv_let(ses, "brand_new", "1")
  expect_identical(get("brand_new", envir = ses$frames[[2L]]$vars), "1")

  # SYMPUT scope 'G' ignores local shadow, 'L' writes innermost local
  mv_symput(ses, "x", "put_g", "g")
  expect_identical(mv_get(ses, "x"), "new_inner") # inner local still shadows global
  expect_identical(get("x", envir = ses$globals), "put_g")
  mv_symput(ses, "x", "put_l", "L")
  expect_identical(mv_get(ses, "x"), "put_l")

  # Default SYMPUT updates existing binding where it lives
  mv_symput(ses, "y", "put_y", NULL)
  expect_identical(get("y", envir = ses$frames[[1L]]$vars), "put_y")
  # New SYMPUT variable goes to innermost non-empty local
  mv_symput(ses, "freshv", "fv", NULL)
  expect_identical(get("freshv", envir = ses$frames[[2L]]$vars), "fv")

  # SYMPUT 'L' with no frames falls back to globals
  ses0 <- new_macro_session()
  mv_symput(ses0, "z0", "v0", "L")
  expect_identical(mv_get(ses0, "z0"), "v0")
  expect_error(mv_symput(ses0, "1bad", "1"), class = "sasonr_runtime_error")

  # Global helpers and auto_unknown helpers
  expect_true(mv_global_exists(ses, "GA"))
  expect_true(mv_global_del(ses, "GA"))
  expect_false(mv_global_del(ses, "GA"))
  expect_false(mv_global_exists(ses, "ga"))
  mac_auto_unknown(ses, "syscc", "custom reason")
  expect_identical(mv_auto_unknown_get(ses, "syscc"), "custom reason")
  mv_auto_unknown_del(ses, "syscc")
  expect_null(mv_auto_unknown_get(ses, "syscc"))
  mv_frames_reset(ses)
  expect_identical(ses$frames, list())
})

test_that("live and pure SYMPUT non-empty local rules agree with computed %GOTO", {
  # Outer non-empty local vs inner empty computed-goto frame vs innermost empty frame
  ses <- new_macro_session()
  ses$frames <- list(
    symtab_a1_frame("outer", list(o = "1"), FALSE),
    symtab_a1_frame("cgframe", list(), TRUE),
    symtab_a1_frame("emptiest", list(), FALSE)
  )
  mv_symput(ses, "newv", "abc", NULL)
  expect_identical(get("newv", envir = ses$frames[[2L]]$vars), "abc")

  st <- sas_symtab(
    locals = list(c(o = "1"), character(), character()),
    local_names = c("outer", "cgframe", "emptiest"),
    computed_goto = c(FALSE, TRUE, FALSE)
  )
  st2 <- symtab_symput(st, "newv", "abc")
  expect_identical(st2@locals[[2L]][["newv"]], "abc")
  expect_false("newv" %in% names(st@locals[[2L]]))

  # All empty non-goto locals -> global fallback
  st_empty <- sas_symtab(
    locals = list(character(), character()),
    local_names = c("e1", "e2"),
    computed_goto = c(FALSE, FALSE)
  )
  st3 <- symtab_symput(st_empty, "gv", "g1")
  expect_identical(st3@globals, c(gv = "g1"))

  # No frames -> L writes global on both live and pure helpers
  s_no <- new_macro_session()
  mv_symput(s_no, "lv", "1", "L")
  st_no <- symtab_symput(sas_symtab(), "lv", "1", "L")
  expect_identical(st_no@globals, c(lv = "1"))
  expect_identical(mv_get(s_no, "lv"), "1")
})

test_that("pure symtab helpers implement scope lookup, LET, SYMPUT and global edits", {
  st <- sas_symtab(
    globals = c(x = "gx", ga = "10"),
    locals = list(c(x = "ox", y = "oy"), c(x = "ix")),
    local_names = c("outer", "inner"),
    computed_goto = c(FALSE, FALSE),
    auto_unknown = c(sysinfo = "start")
  )
  expect_identical(symtab_find(st, "X"), 2L)
  expect_identical(symtab_find(st, "y"), 1L)
  expect_identical(symtab_find(st, "ga"), 0L)
  expect_identical(symtab_find(st, "missing"), -1L)
  expect_identical(symtab_get(st, "x"), "ix")
  expect_identical(symtab_get(st, "y"), "oy")
  expect_identical(symtab_get(st, "ga"), "10")
  expect_null(symtab_get(st, "missing"))

  # LET updates existing global without changing local
  st_let <- symtab_let(st, "GA", "11")
  expect_identical(symtab_get(st_let, "ga"), "11")
  expect_identical(st@globals[["ga"]], "10")
  # LET new name in closest local (last element)
  st_let2 <- symtab_let(st, "newv", "n1")
  expect_identical(st_let2@locals[[2L]][["newv"]], "n1")
  expect_true("newv" %in% names(st_let2@locals[[2L]]))
  # LET on empty locals creates in globals
  st_let3 <- symtab_let(sas_symtab(globals = c(a = "1")), "b", "2")
  expect_identical(st_let3@globals, c(a = "1", b = "2"))

  # SYMPUT G, L and default
  st_g <- symtab_symput(st, "x", "sg", "G")
  expect_identical(st_g@globals[["x"]], "sg")
  expect_identical(st_g@locals[[2L]][["x"]], "ix")
  st_l <- symtab_symput(st, "y", "sl", "L")
  expect_identical(st_l@locals[[2L]][["y"]], "sl")
  expect_identical(st_l@locals[[1L]][["y"]], "oy")
  st_def <- symtab_symput(st, "ga", "sga")
  expect_identical(st_def@globals[["ga"]], "sga")

  # Global set/del and auto_unknown set/clear
  st_gs <- symtab_global_set(st, "newg", "v")
  expect_identical(symtab_get(st_gs, "newg"), "v")
  st_gd <- symtab_global_del(st_gs, "newg")
  expect_identical(st_gd@globals, st@globals)
  st_au <- symtab_auto_unknown_set(st, "sqlrc", "sql reason")
  expect_identical(st_au@auto_unknown[["sqlrc"]], "sql reason")
  st_au0 <- symtab_auto_unknown_set(st_au, c("sqlrc", "sysinfo"), NULL)
  expect_identical(st_au0@auto_unknown, character())

  # Pure helpers reject invalid names and non-string values
  expect_error(symtab_let(st, "1bad", "x"), class = "sasonr_error")
  expect_error(symtab_global_set(st, "a", NA_character_), class = "sasonr_error")
  expect_error(symtab_global_set(st, "a", 1), class = "sasonr_error")
})

test_that("end-to-end %LET scope, generated names and global verbs keep behavior", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_run("%let n = x; %let &n = 7;", session = s)
  expect_identical(symtab_get(s$symtab, "x"), "7")

  prog <- paste(
    "%let shared = outer0;",
    "%macro m1; %local loc_only; %let shared = changed; %let loc_only = innerx;",
    "%global saved_shared saved_x; %let saved_shared = &shared; %let saved_x = &loc_only; %mend;",
    "%m1;"
  )
  sas_run(prog, session = s)
  expect_identical(symtab_get(s$symtab, "saved_shared"), "changed")
  expect_identical(symtab_get(s$symtab, "saved_x"), "innerx")
  expect_null(symtab_get(s$symtab, "loc_only"))

  n_touch <- 0L
  ad <- mac_ctx()
  old_gw <- ad$on_global_write
  on.exit(ad$on_global_write <- old_gw, add = TRUE)
  ad$on_global_write <- function(nm) n_touch <<- n_touch + 1L
  sas_macro_let(s, keep = "yes", dropme = "1")
  expect_equal(n_touch, 0L)
  sas_macro_let(s, dropme = NULL)
  expect_false("dropme" %in% names(s$symtab@globals))
  sas_macro_symdel(s, "keep")
  expect_false("keep" %in% names(s$symtab@globals))
  expect_equal(n_touch, 0L)
  expect_warning(sas_macro_symdel(s, "keep"), "not found")
})
test_that("session_leave keeps globals and auto_unknown and clears local frames", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  sas_macro_let(s, keep = "yes")
  s$symtab <- symtab_auto_unknown_set(s$symtab, "sysinfo", "a custom step")
  sas_run("%macro mleave; %let inside = 1; %mend; %mleave;", session = s)
  session_leave(s)
  expect_length(s$symtab@locals, 0L)
  expect_null(s$rt$macro_ctx$exec)
  expect_false(s$busy)
  expect_identical(symtab_get(s$symtab, "keep"), "yes")
  expect_identical(s$symtab@auto_unknown[["sysinfo"]], "a custom step")
  st <- s$symtab
  expect_identical(st@locals, list())
  expect_identical(st@local_names, character())
  expect_identical(st@computed_goto, logical())
  expect_identical(st@auto_unknown[["sysinfo"]], "a custom step")

  sas_run("%let after_leave = ok;", session = s)
  expect_identical(symtab_get(s$symtab, "after_leave"), "ok")
})

test_that("live %DO loop performs zero sas_symtab builds or snapshots", {
  orig_snap <- mv_symtab_snapshot
  orig_ctor <- sas_symtab
  n_snap <- 0L
  n_ctor <- 0L
  mk <- function(n) {
    sprintf(
      "%%macro ml; %%do i = 1 %%to %d; %%let v&i = &i; %%end; %%global last_v; %%let last_v = &v%d; %%mend; %%ml;",
      n,
      n
    )
  }
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  for (k in 1:200) {
    s$symtab <- symtab_global_set(s$symtab, paste0("g", k), as.character(k))
  }
  sas_run(mk(100L), session = s) # warm up before counting
  testthat::local_mocked_bindings(
    mv_symtab_snapshot = function(ses) {
      n_snap <<- n_snap + 1L
      orig_snap(ses)
    },
    sas_symtab = function(...) {
      n_ctor <<- n_ctor + 1L
      orig_ctor(...)
    },
    .package = "sasonr"
  )
  sas_run(mk(2000L), session = s)
  n_snap_2000 <- n_snap
  n_ctor_2000 <- n_ctor
  n_snap <- 0L
  n_ctor <- 0L
  sas_run(mk(8000L), session = s)
  expect_identical(n_snap_2000, 0L)
  expect_identical(n_ctor_2000, 0L)
  expect_identical(n_snap, 0L)
  expect_identical(n_ctor, 0L)
  expect_identical(symtab_get(s$symtab, "last_v"), "8000")
})

test_that("macro %DO %LET scaling is linear (perf tier)", {
  skip_if_not_perf()
  mk <- function(n) {
    sprintf(
      "%%macro ml; %%do i = 1 %%to %d; %%let v&i = &i; %%end; %%global last_v; %%let last_v = &v%d; %%mend; %%ml;",
      n,
      n
    )
  }
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  for (k in 1:200) {
    s$symtab <- symtab_global_set(s$symtab, paste0("g", k), as.character(k))
  }
  sas_run(mk(200L), session = s) # warm up
  t2000 <- min(replicate(2, system.time(sas_run(mk(2000L), session = s))[["elapsed"]]))
  t8000 <- min(replicate(2, system.time(sas_run(mk(8000L), session = s))[["elapsed"]]))
  ratio <- t8000 / max(t2000, 0.02)
  cat(sprintf("LINEARITY t2000=%.6f t8000=%.6f ratio=%.4f\n", t2000, t8000, ratio))
  expect_lt(ratio, 8)
  expect_identical(symtab_get(s$symtab, "last_v"), "8000")
})
