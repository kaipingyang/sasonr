# Core-4 tests: session destination state lives only in ods_dest.

test_that("legacy destination fields are absent and ods_dest persists before errors", {
  s <- sas_session(work = list(d = data.frame(x = 1:3)))
  on.exit(sas_session_close(s), add = TRUE)
  legacy <- c("ods_listing", "ods_html", "ods_html_file", "ods_rtf", "lst_page_count")
  expect_identical(intersect(legacy, names(s)), character())
  expect_length(names(s), 42L)
  expect_true(all(c("ods_settings", "ods_dest") %in% names(s)))
  expect_true(all(c("symtab", "macros") %in% names(s)))
  expect_false("macro" %in% names(s))
  expect_true(S7::S7_inherits(s$ods_dest, sasonr.ods::sas_ods_dest))
  expect_true(s$ods_dest@listing_open)
  expect_true(s$ods_dest@html_open)
  expect_identical(s$ods_dest@lst_page_count, 0L)

  tryCatch(
    sas_run(
      "ods listing close; data z; set no_such_member_c4xyz; run;",
      session = s,
      on_error = "abort"
    ),
    error = function(e) NULL
  )
  expect_false(s$ods_dest@listing_open)
  expect_true(s$ods_dest@html_open)
})

test_that("sas_ods_html(session) renders from ods_dest opened by sas_ods_open", {
  s <- sas_session(work = list(a = data.frame(x = c(1, 2, 4))))
  on.exit(sas_session_close(s), add = TRUE)
  out <- withr::local_tempfile(fileext = ".html")
  expect_error(sas_ods_html(s), "sas_ods_open", class = "sasonr_error")
  s |> sas_ods_open("html", file = out, style = "HTMLBlue")
  expect_true(s$ods_dest@html_open)
  expect_identical(s$ods_dest@html_file$file, out)
  s |> sas_proc_step(sas_proc_means(data = "a", var = x))
  doc <- sas_ods_html(s)
  expect_match(doc, "<table", fixed = TRUE)
  expect_false(file.exists(out))

  f_copy <- tempfile(fileext = ".html")
  on.exit(unlink(f_copy), add = TRUE)
  res_w <- withVisible(sas_ods_html(s, file = f_copy))
  expect_false(res_w$visible)
  expect_identical(res_w$value, doc)
  expect_identical(paste(readLines(f_copy), collapse = "\n"), doc)

  s |> sas_ods_close("html")
  expect_true(file.exists(out))
  expect_null(s$ods_dest@html_file)
  expect_false(s$ods_dest@html_open)
  expect_identical(paste(readLines(out), collapse = "\n"), doc)
  expect_error(sas_ods_html(s), "sas_ods_open", class = "sasonr_error")
})

test_that("HTML and RTF destinations opened by program statements write and persist", {
  s <- sas_session(work = list(a = data.frame(x = c(1, 2, 3))))
  on.exit(sas_session_close(s), add = TRUE)
  f_html <- withr::local_tempfile(fileext = ".html")
  f_rtf <- withr::local_tempfile(fileext = ".rtf")
  f_html_s <- gsub("\\", "/", f_html, fixed = TRUE)
  f_rtf_s <- gsub("\\", "/", f_rtf, fixed = TRUE)

  r <- sas_run(
    paste0(
      "ods html file='",
      f_html_s,
      "';\n",
      "proc means data=a mean; var x; run;\n",
      "ods html close;\n"
    ),
    session = s
  )
  sas_run(
    paste0(
      "ods rtf file='",
      f_rtf_s,
      "';\n",
      "proc print data=a; var x; run;\n",
      "ods rtf close;\n"
    ),
    session = s
  )
  expect_true(file.exists(f_html))
  expect_true(file.exists(f_rtf))
  expect_null(s$ods_dest@html_file)
  expect_null(s$ods_dest@rtf_file)
  expect_false(s$ods_dest@html_open)
  html_on_disk <- paste(readLines(f_html), collapse = "\n")
  expect_match(html_on_disk, "<table", fixed = TRUE)
  expect_identical(html_on_disk, sas_ods_html(r))

  sas_run("ods html;", session = s)
  expect_true(s$ods_dest@html_open)
  sas_run("ods listing close;", session = s)
  expect_false(s$ods_dest@listing_open)
  expect_true(s$ods_dest@html_open)
})

test_that("sas_ods_html(sas_ods) renders context titles and footnotes like program HTML", {
  r <- sas_run(
    paste0(
      "title 'Alpha title'; footnote 'Alpha foot';\n",
      "proc means data=have mean; by g; var x; run;\n",
      "title 'Beta title'; footnote 'Beta foot';\n",
      "proc freq data=have; tables g; run;\n"
    ),
    work = list(have = data.frame(g = c("a", "b"), x = c(1, 2)))
  )
  expect_true(S7::S7_inherits(r$ods, sasonr.ods::sas_ods))
  doc_ods <- sas_ods_html(r$ods)
  expect_identical(doc_ods, sas_ods_html(r))
  expect_match(doc_ods, '<div class="sas-title">Alpha title</div>', fixed = TRUE)
  expect_match(doc_ods, '<div class="sas-title">Beta title</div>', fixed = TRUE)
  expect_match(doc_ods, '<div class="sas-footnote">Alpha foot</div>', fixed = TRUE)
  expect_match(doc_ods, '<div class="sas-footnote">Beta foot</div>', fixed = TRUE)
  expect_identical(length(gregexpr('class="sas-title"', doc_ods, fixed = TRUE)[[1L]]), 2L)
  expect_identical(length(gregexpr('class="sas-footnote"', doc_ods, fixed = TRUE)[[1L]]), 2L)

  # styled titles fail loud in sas_ods_html on a sas_ods value as in program HTML
  r_styled <- sas_run(
    paste0(
      "title J=R 'Right styled';\n",
      "proc means data=have mean; var x; run;\n"
    ),
    work = list(have = data.frame(x = c(1, 2)))
  )
  expect_error(sas_ods_html(r_styled), "TITLE or FOOTNOTE options")
  expect_error(sas_ods_html(r_styled$ods), "TITLE or FOOTNOTE options")
})

test_that("engine HTML chunk store appends and rewinds without list growth", {
  eng <- new.env(parent = emptyenv())
  eng$html_env <- new.env(hash = TRUE, parent = emptyenv())
  eng$html_n <- 0L
  p1 <- list(list(tag = "one"), list(tag = "two"))
  p2 <- list(list(tag = "three"))
  eng_html_append(eng, list())
  eng_html_append(eng, p1)
  eng_html_append(eng, p2)
  expect_identical(eng$html_n, 3L)
  expect_identical(eng_html_values(eng), c(p1, p2))

  eng$html_n <- 1L
  expect_identical(eng_html_values(eng), p1[1])
  eng_html_append(eng, p2)
  expect_identical(eng$html_n, 2L)
  expect_identical(eng_html_values(eng), c(p1[1], p2))
})
