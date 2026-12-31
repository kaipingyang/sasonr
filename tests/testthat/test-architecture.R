# Dependency rules of the package source (R/ parsed, not run).

pkg_r_dir <- function() {
  d <- testthat::test_path("..", "..", "R")
  if (!dir.exists(d)) {
    testthat::skip("package sources (R/) not available")
  }
  d
}

# The log stores (R/log.R): only R/log.R, R/log_catalog.R, R/log_render.R ...
# may assign them.
log_store_fields <- c(
  "log",
  ".log",
  "events",
  "log_programs",
  "program",
  "src_line",
  "step_no",
  "step_count",
  "approx",
  "log_rows",
  "event_ends"
)
log_files_re <- "^log(_[a-z]+)?\\.R$"

# The fields an assignment writes: for `a$b[[1]]$c <- v` the names b and c.
assigned_fields <- function(lhs) {
  out <- character()
  while (is.call(lhs)) {
    f <- lhs[[1]]
    if (identical(f, as.name("$")) || identical(f, as.name("@"))) {
      out <- c(out, as.character(lhs[[3]]))
    } else if (identical(f, as.name("[[")) && length(lhs) >= 3 && is.character(lhs[[3]])) {
      out <- c(out, lhs[[3]])
    }
    lhs <- lhs[[2]]
  }
  out
}

# The function a call calls ("assign" for assign() and base::assign()).
call_fn <- function(x) {
  f <- x[[1]]
  if (is.name(f)) {
    return(as.character(f))
  }
  if (
    is.call(f) &&
      length(f) == 3 &&
      (identical(f[[1]], as.name("::")) || identical(f[[1]], as.name(":::")))
  ) {
    return(as.character(f[[3]]))
  }
  ""
}

# The literal names an assigning call writes: assign("x", ...) / assign(x = "x"),
# rlang::env_poke(env, "x", ...), rlang::env_bind(env, x = ...), list2env(list(x = ...), ...).
called_names <- function(x, fn) {
  a <- as.list(x)[-1]
  nm <- names(a) %||% rep("", length(a))
  lit <- function(v) if (is.character(v)) v else character()
  switch(
    fn,
    assign = ,
    delayedAssign = lit(if ("x" %in% nm) a[[which(nm == "x")[1]]] else a[[which(!nzchar(nm))[1]]]),
    env_poke = lit(
      if ("nm" %in% nm) {
        a[[which(nm == "nm")[1]]]
      } else if (sum(!nzchar(nm)) >= 2) {
        a[[which(!nzchar(nm))[2]]]
      }
    ),
    env_bind = ,
    env_bind_lazy = setdiff(nm, c("", ".env")),
    list2env = {
      l <- a[[which(!nzchar(nm))[1]]]
      if (is.call(l) && call_fn(l) == "list") {
        setdiff(names(as.list(l)[-1]) %||% character(), "")
      } else {
        character()
      }
    },
    character()
  )
}

# Every write in `expr` to one of `fields`, as deparsed text.
log_store_writes <- function(expr, fields) {
  hits <- character()
  walk <- function(x) {
    if (!is.call(x)) {
      return()
    }
    fn <- call_fn(x)
    if (fn %in% c("<-", "=", "<<-") && length(x) == 3) {
      lhs <- x[[2]]
      bare <- is.name(lhs) &&
        (fn == "<<-" || as.character(lhs) == ".log") &&
        as.character(lhs) %in% fields
      if (bare || any(assigned_fields(lhs) %in% fields)) {
        hits <<- c(hits, paste(deparse(lhs), collapse = ""))
      }
    }
    if (fn %in% c("assign", "delayedAssign", "env_poke", "env_bind", "env_bind_lazy", "list2env")) {
      w <- intersect(called_names(x, fn), fields)
      if (length(w)) hits <<- c(hits, paste0(fn, "(\"", w, "\")"))
    }
    for (a in as.list(x)[-1]) {
      if (!missing(a)) walk(a)
    }
  }
  for (e in as.list(expr)) {
    walk(e)
  }
  hits
}

# Accepted gaps until spec 06 M4 (the message buffers and callbacks still
# carry text into the log outside R/log*.R): rt$notes, rt$proc_notes,
# ct$notes, rt$reads, rt$flow_note, and the rt$on_note / on_warn / on_error
# and ses$on_put callbacks called from other files.  Generated step code
# appends PUT lines and the PDV dump to the step buffer `.log` inside code
# templates (codegen_tidy.R). Since the code generator builds language
# objects, the PDV dump template is visible to the check; it stays an accepted
# gap (listed below) until generated code writes the log through R/log*.R.
test_that("only R/log*.R writes the log stores", {
  files <- list.files(pkg_r_dir(), pattern = "[.][Rr]$", full.names = TRUE)
  expect_gt(length(files), 0)
  bad <- character()
  for (f in files[!grepl(log_files_re, basename(files))]) {
    w <- log_store_writes(parse(f, keep.source = FALSE), log_store_fields)
    if (length(w)) bad <- c(bad, paste0(basename(f), ": ", w))
  }
  accepted <- "codegen_tidy.R: .log"
  expect_identical(setdiff(bad, accepted), character())
})

test_that("the SQL layout planner reads no session", {
  src <- paste(
    readLines(file.path(pkg_r_dir(), "sql_layout.R"), warn = FALSE),
    collapse = "\n"
  )
  expect_false(grepl("\\b(eng|ses|s)\\$", src))
  expect_false(grepl("session_set_last|lib_header_meta|lib_is_key|lib_written", src))
})

test_that("the log store check finds writes", {
  ex <- parse(
    text = c(
      "eng$log <- c(eng$log, 'x')",
      "env$.log <- character()",
      "s$events[[1]] <- 1",
      "assign('.log', 1, envir = e)",
      "base::assign(x = 'events', 1, envir = e)",
      ".log <<- 1",
      "log <<- 2",
      "rlang::env_poke(e, 'program', 1)",
      "rlang::env_bind(e, step_no = 1)",
      "list2env(list(src_line = 1), e)",
      "rt$approx <- 'f'",
      "x <- eng$log",
      "f(eng$log)",
      "log <- 1",
      "list(log = 1)"
    )
  )
  expect_length(log_store_writes(ex, log_store_fields), 11)
  expect_true(grepl(log_files_re, "log_render.R"))
  expect_false(grepl(log_files_re, "logistic.R"))
})

test_that("one function builds the columns of the TABULATE output data set", {
  files <- list.files(pkg_r_dir(), pattern = "[.][Rr]$", full.names = TRUE)
  env <- asNamespace("sasonr")
  hits <- character()
  for (f in files) {
    exprs <- parse(f, keep.source = FALSE)
    for (e in exprs) {
      if (
        is.call(e) &&
          identical(e[[1]], as.name("<-")) &&
          is.name(e[[2]]) &&
          is.call(e[[3]]) &&
          identical(e[[3]][[1]], as.name("function")) &&
          any(grepl("Table for Observation", deparse(e[[3]]), fixed = TRUE))
      ) {
        hits <- c(hits, as.character(e[[2]]))
      }
    }
  }
  expect_identical(hits, "tab_output_data")
  expect_true(is.function(get("tab_output_data", envir = env)))
})

# Layers (spec 09 section 1) ----------------------------------------------------

arch_layer_order <- c(
  "base",
  "fn",
  "state",
  "values",
  "lex",
  "macro",
  "parse",
  "analyze",
  "codegen",
  "ods",
  "engine",
  "api",
  "ide"
)

arch_read_csv <- function(name) {
  utils::read.csv(
    testthat::test_path("fixtures", name),
    comment.char = "#",
    stringsAsFactors = FALSE
  )
}

# The calls between files of R/: for each top-level function definition
# (`name <- function`), the package functions it calls by name. The graph is
# static (R's parser), so calls through do.call(), match.fun() or a function
# held in a variable are not seen.
arch_call_edges <- function(rdir) {
  files <- list.files(rdir, pattern = "[.]R$", full.names = TRUE)
  files <- files[!grepl("^doc_", basename(files))]
  defs <- list()
  bodies <- list()
  for (f in files) {
    for (e in parse(f, keep.source = FALSE)) {
      if (
        is.call(e) &&
          (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
          is.name(e[[2]]) &&
          is.call(e[[3]]) &&
          identical(e[[3]][[1]], as.name("function"))
      ) {
        nm <- as.character(e[[2]])
        defs[[nm]] <- basename(f)
        bodies[[length(bodies) + 1L]] <- list(fn = nm, file = basename(f), body = e[[3]])
      }
    }
  }
  called <- function(x) {
    out <- character()
    walk <- function(x) {
      if (!is.call(x)) {
        return()
      }
      if (is.name(x[[1]])) {
        out <<- c(out, as.character(x[[1]]))
      } else {
        walk(x[[1]])
      }
      for (a in as.list(x)[-1]) {
        if (!missing(a)) walk(a)
      }
    }
    walk(x)
    unique(out)
  }
  rows <- lapply(bodies, function(b) {
    to <- intersect(called(b$body), names(defs))
    if (!length(to)) {
      return(NULL)
    }
    data.frame(
      from_file = b$file,
      from_fn = b$fn,
      to_file = unlist(defs[to]),
      to_fn = to,
      stringsAsFactors = FALSE
    )
  })
  e <- do.call(rbind, rows)
  e[e$from_file != e$to_file, , drop = FALSE]
}

test_that("the ods layer sits between codegen and engine (spec 14 section E)", {
  expect_identical(
    match(c("codegen", "ods", "engine"), arch_layer_order),
    match("codegen", arch_layer_order) + 0:2
  )
})

test_that("every file of R/ has a layer, and calls run from higher layers to lower ones", {
  rdir <- pkg_r_dir()
  layers <- arch_read_csv("architecture_layers.csv")
  expect_true(all(layers$layer %in% arch_layer_order))
  files <- list.files(rdir, pattern = "[.]R$")
  files <- files[!grepl("^doc_", files)]
  expect_identical(setdiff(files, layers$file), character())
  rank <- stats::setNames(match(layers$layer, arch_layer_order), layers$file)
  e <- arch_call_edges(rdir)
  up <- e[rank[e$to_file] > rank[e$from_file], , drop = FALSE]
  # calls out of the function layer are checked, more strictly, by the
  # function-layer test below
  up <- up[layers$layer[match(up$from_file, layers$file)] != "fn", , drop = FALSE]
  found <- unique(paste(up$from_file, up$from_fn, "->", up$to_file, up$to_fn))
  acc <- arch_read_csv("architecture_accepted.csv")
  accepted <- paste(acc$from_file, acc$from_fn, "->", acc$to_file, acc$to_fn)
  # a new call against the order fails; an accepted call that is gone must be
  # removed from the list
  expect_identical(setdiff(found, accepted), character())
  expect_identical(setdiff(accepted, found), character())
})

# The function layer (spec 04 section 4.7) ------------------------------------

# The files of the function layer (layer `fn`) are meant to become a package
# of their own, usable without the parser and the engine: they may use only
# their own layer and `base`.  For every top-level expression of an fn file
# (a function definition, or a top-level assignment such as a table), the
# package functions it calls and the package-level variables it reads that are
# defined only in other layers.  As in arch_call_edges(), calls through
# do.call(), match.fun() or a function held in a variable are not seen.
arch_fn_crossings <- function(rdir, layers) {
  files <- list.files(rdir, pattern = "[.]R$", full.names = TRUE)
  files <- files[!grepl("^doc_", basename(files))]
  own <- layers$file[layers$layer %in% c("fn", "base")]
  fn_files <- layers$file[layers$layer == "fn"]
  is_assign <- function(e) {
    is.call(e) &&
      (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
      is.name(e[[2]])
  }
  is_fun <- function(e) is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))
  fun_out <- character()
  var_out <- character()
  fun_own <- character()
  var_own <- character()
  exprs <- list()
  for (f in files) {
    ex <- parse(f, keep.source = FALSE)
    b <- basename(f)
    if (b %in% fn_files) {
      exprs[[b]] <- ex
    }
    for (e in ex) {
      if (!is_assign(e)) {
        next
      }
      nm <- as.character(e[[2]])
      if (is_fun(e)) {
        if (b %in% own) fun_own <- c(fun_own, nm) else fun_out[nm] <- b
      } else {
        if (b %in% own) var_own <- c(var_own, nm) else var_out[nm] <- b
      }
    }
  }
  fun_out <- fun_out[!names(fun_out) %in% fun_own]
  # a variable defined at top level outside the layer is a crossing even when
  # an fn file extends it (fn_table <- modifyList(fn_table, ...))
  var_out <- var_out[!names(var_out) %in% fun_own]
  rows <- list()
  for (b in names(exprs)) {
    for (e in exprs[[b]]) {
      from <- if (is_assign(e)) as.character(e[[2]]) else "<top level>"
      body <- if (is_assign(e)) e[[3]] else e
      hits <- character()
      walk <- function(x) {
        if (is.name(x)) {
          v <- as.character(x)
          if (v %in% names(var_out)) {
            hits <<- c(hits, v)
          }
          return()
        }
        if (!is.call(x)) {
          return()
        }
        if (is.name(x[[1]])) {
          v <- as.character(x[[1]])
          if (v %in% names(fun_out)) hits <<- c(hits, v)
        } else {
          walk(x[[1]])
        }
        a <- as.list(x)[-1]
        if (identical(x[[1]], as.name("$")) || identical(x[[1]], as.name("@"))) {
          a <- a[1]
        }
        for (y in a) {
          if (!missing(y)) walk(y)
        }
      }
      walk(body)
      hits <- unique(hits)
      if (length(hits)) {
        to_file <- ifelse(hits %in% names(fun_out), fun_out[hits], var_out[hits])
        rows[[length(rows) + 1L]] <- data.frame(
          from_file = b,
          from_fn = from,
          to_file = unname(to_file),
          to_fn = hits,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  unique(do.call(rbind, rows))
}

test_that("the function layer uses only itself and base (allow-list can only shrink)", {
  rdir <- pkg_r_dir()
  layers <- arch_read_csv("architecture_layers.csv")
  testthat::skip_if_not(any(layers$layer == "fn"), "the function layer is in sasonr.functions")
  expect_true(any(layers$layer == "fn"))
  e <- arch_fn_crossings(rdir, layers)
  found <- unique(paste(e$from_file, e$from_fn, "->", e$to_file, e$to_fn))
  acc <- arch_read_csv("architecture_fn_crossings.csv")
  expect_true(all(nzchar(acc$reason)))
  accepted <- paste(acc$from_file, acc$from_fn, "->", acc$to_file, acc$to_fn)
  # a new crossing fails; a crossing that is gone must be removed from the list
  expect_identical(setdiff(found, accepted), character())
  expect_identical(setdiff(accepted, found), character())
})
