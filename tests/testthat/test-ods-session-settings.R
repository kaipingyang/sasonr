# Core-2 session settings value and stamped ODS table context tests.

test_that("session holds two ODS values and drops the ten settings fields", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  gone <- c(
    "titles",
    "footnotes",
    "titles_styled",
    "footnotes_styled",
    "title_segs",
    "footnote_segs",
    "ods_escapechar",
    "ods_proclabel",
    "ods_trace",
    "ods_output"
  )
  expect_true(all(!gone %in% names(s)))
  expect_true("ods_settings" %in% names(s))
  expect_true("ods_dest" %in% names(s))
  expect_true(S7::S7_inherits(s$ods_settings, sas_ods_settings))
  expect_true(S7::S7_inherits(s$ods_dest, sas_ods_dest))
  expect_identical(s$ods_settings@titles, sasonr.functions::settings_default_titles())
  expect_identical(s$ods_settings@escapechar, "")
  expect_true(s$ods_dest@listing_open)
  expect_true(s$ods_dest@html_open)
})

test_that("ODS settings carry across submissions and stamp table context", {
  s <- sas_session(work = list(a = data.frame(x = c(1, 2, 3), g = c("A", "B", "A"))))
  on.exit(sas_session_close(s), add = TRUE)

  sas_title(s, "CarryTitle", n = 1L, .resolve = FALSE)
  sas_footnote(s, "CarryFoot", n = 1L, .resolve = FALSE)
  sas_ods_output(s, Summary = "m_sum")
  sas_ods_proclabel(s, "MeanLabel")
  r1 <- sas_run("ods escapechar='^'; ods trace on; proc means data=a; var x; run;", session = s)
  expect_identical(r1$status, "ok")

  # One PROC step consumed the pending proclabel and ODS OUTPUT requests, and
  # ODS OUTPUT wrote the requested WORK data set.
  expect_null(s$ods_settings@proclabel)
  expect_identical(s$ods_settings@ods_output, list())
  expect_identical(s$ods_settings@escapechar, "^")
  expect_true(s$ods_settings@ods_trace)
  expect_true("m_sum" %in% names(sas_work(s)))
  expect_true(length(r1$ods@tables) > 0L)
  expect_identical(r1$ods@tables[[1L]]@context@proclabel, "MeanLabel")

  r2 <- sas_run("proc means data=a; var x; run;", session = s)
  expect_identical(r2$status, "ok")
  expect_true(s$ods_settings@ods_trace)
  ods2 <- r2$ods
  expect_true(S7::S7_inherits(ods2, sas_ods))
  expect_true(length(ods2@tables) > 0L)
  ctx <- ods2@tables[[1L]]@context
  expect_identical(ctx@titles, s$ods_settings@titles)
  expect_true("CarryTitle" %in% ctx@titles)
  expect_true("CarryFoot" %in% ctx@footnotes)
  expect_identical(ctx@escapechar, "^")
  expect_null(ctx@proclabel)
  expect_true(is.integer(ctx@step) && ctx@step >= 0L)

  # Listing and HTML output keep their title and footnote lines once each.
  lst <- sas_ods_listing(r2)
  expect_identical(sum(grepl("CarryTitle", lst, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("CarryFoot", lst, fixed = TRUE)), 1L)
  html <- sas_ods_html(r2)
  expect_identical(sum(grepl("CarryTitle", html, fixed = TRUE)), 1L)

  # proclabel of a step is stamped onto its tables and then cleared
  sas_ods_proclabel(s, "StepLbl")
  r3 <- sas_run("proc print data=a(obs=1); run;", session = s)
  expect_true(length(r3$ods@tables) > 0L)
  ctx3 <- r3$ods@tables[[1L]]@context
  expect_identical(ctx3@proclabel, "StepLbl")
  expect_null(s$ods_settings@proclabel)
})

test_that("settings set before an error still persist on the session", {
  s <- sas_session()
  on.exit(sas_session_close(s), add = TRUE)
  tryCatch(
    sas_run(
      "title 'BeforeErr'; footnote 'FootErr'; data b; set no_such_member_xyz; run;",
      session = s,
      on_error = "abort"
    ),
    error = function(e) NULL
  )
  expect_true(any(grepl("BeforeErr", s$ods_settings@titles, fixed = TRUE)))
  expect_true(any(grepl("FootErr", s$ods_settings@footnotes, fixed = TRUE)))
})

test_that("session ods_dest value is authoritative and carries across submissions", {
  s <- sas_session(work = list(d = data.frame(x = 1:3)))
  on.exit(sas_session_close(s), add = TRUE)
  expect_true(s$ods_dest@listing_open)
  expect_true(s$ods_dest@html_open)
  sas_run("ods listing close; proc print data=d; run;", session = s)
  expect_false(s$ods_dest@listing_open)
  expect_true(s$ods_dest@html_open)
  expect_identical(s$ods_dest@lst_page_count, 0L)
  sas_run("ods listing; ods html close;", session = s)
  expect_true(s$ods_dest@listing_open)
  expect_false(s$ods_dest@html_open)
  sas_run("proc print data=d; run;", session = s)
  expect_gt(s$ods_dest@lst_page_count, 0L)
  for (nm in c("ods_listing", "ods_html", "ods_html_file", "ods_rtf", "lst_page_count")) {
    expect_false(nm %in% names(s))
  }
})
