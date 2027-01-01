# The compiler-bound sink of the macro processor (code_sink()): what reaches
# the executor does not depend on how the text is cut into pieces.

sink_record <- function(pieces, frames = list(), mprint = FALSE) {
  ses <- new_macro_session()
  got <- list()
  ad <- mac_ctx()
  old_exec <- ad$exec
  old_mp <- ad$on_mprint
  on.exit(
    {
      ad$exec <- old_exec
      ad$on_mprint <- old_mp
    },
    add = TRUE
  )
  ad$exec <- function(text, line, prov, dd = NULL) {
    k <- length(got) + 1L
    got[[k]] <<- list(
      text = text,
      line = line,
      call = prov$call,
      off = prov$off,
      col = prov$col
    )
  }
  mp <- character()
  if (mprint) {
    ad$on_mprint <- function(text, name, line) {
      k <- length(mp) + 1L
      mp[[k]] <<- paste0(name, ": ", text)
    }
  }
  ses$frames <- frames
  s <- code_sink(ses)
  for (p in pieces) {
    if (!is.null(p$line)) {
      ses$line <- p$line
    }
    s$add(p$text, mapped = isTRUE(p$mapped), cols = p$cols)
  }
  if (length(frames) && mprint) {
    s$mprint_end(length(frames))
  }
  s$finish()
  list(exec = got, mprint = mp)
}

# `text` cut into pieces of `size` characters (program text: each piece
# added on its program line, as the scanner does)
sink_cut <- function(text, size, mapped = FALSE) {
  n <- nchar(text)
  starts <- seq(1L, n, by = size)
  nl <- c(0L, cumsum(strsplit(text, "")[[1L]] == "\n"))
  lapply(starts, function(a) {
    list(
      text = substr(text, a, min(n, a + size - 1L)),
      mapped = mapped,
      line = if (mapped) 1L + nl[[a]]
    )
  })
}

test_that("program text: the same steps and lines in one piece or many", {
  text <- "options nodate;\ndata a;\n  x = 'a;b';\n  * note; y = 2;\nrun;\nproc print data=a;\nrun;\n"
  one <- sink_record(list(list(text = text, mapped = TRUE, line = 1L)))
  expect_equal(
    vapply(one$exec, `[[`, "", "text"),
    c(
      "options nodate;",
      "data a;\n  x = 'a;b';\n  * note; y = 2;\nrun;",
      "proc print data=a;\nrun;"
    )
  )
  expect_equal(vapply(one$exec, `[[`, 1L, "line"), c(1L, 2L, 6L))
  for (size in c(1L, 2L, 3L, 7L)) {
    expect_identical(sink_record(sink_cut(text, size, mapped = TRUE)), one)
  }
})

test_that("macro-generated text: call source and MPRINT do not depend on the pieces", {
  frames <- list(list(name = "m", call_id = 3L, lead = 2L))
  text <- "data b; set a; z = \"x;y\"; run; %str x"
  one <- sink_record(list(list(text = text)), frames = frames, mprint = TRUE)
  expect_equal(vapply(one$exec, `[[`, "", "text"), c("data b; set a; z = \"x;y\"; run;", " %str x"))
  expect_equal(one$exec[[1L]]$call, rep(3L, 30L))
  expect_equal(one$exec[[1L]]$off, 2L + seq_len(30L))
  expect_equal(
    one$mprint,
    c("m: data b;", "m:  set a;", "m:  z = \"x;y\";", "m:  run;", "m:  %str x")
  )
  for (size in c(1L, 4L, 9L)) {
    expect_identical(sink_record(sink_cut(text, size), frames = frames, mprint = TRUE), one)
  }
})

test_that("a line break inside a quoted string of macro text fails loud", {
  expect_error(
    sink_record(list(list(text = "data a; x = 'a"), list(text = "\nb'; run;"))),
    class = "sasonr_unsupported"
  )
})

test_that("state read through the bindings includes the pending pieces", {
  ses <- new_macro_session()
  ad <- mac_ctx()
  old_exec <- ad$exec
  on.exit(ad$exec <- old_exec, add = TRUE)
  ad$exec <- function(text, line, prov, dd = NULL) NULL
  s <- code_sink(ses)
  expect_true(s$at_stmt_start())
  s$add("data a")
  expect_false(s$at_stmt_start())
  expect_false(s$step)
  s$add(";")
  expect_true(s$step)
  expect_equal(s$acc_n, 7L)
  s$add(" datalines")
  s$add(";")
  expect_true(s$dl)
})
