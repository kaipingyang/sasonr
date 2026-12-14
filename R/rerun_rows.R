# A data error in a vectorised L1 step: re-run only the rows with an error.
#
# An L1 step keeps no state across rows: the values and the log of iteration
# i depend on input row i and on `_N_` = i only.  When its vectorised run
# meets a data error, the row-by-row run (L3) is needed only for the log of
# the rows with an error (their NOTEs, `_ERROR_`, the PDV dump, the ERRORS=
# limit).  The engine then
#
#   1. finds those rows (`E`) by running the vectorised code on parts of the
#      rows, splitting the parts that meet an error (group testing); the
#      parts that meet none are kept: each such run must also write nothing
#      to the log and leave no other record, else the whole step is re-run
#      row by row as before;
#   2. runs the row-by-row code on the rows `E` only, with their own `_N_`;
#   3. puts the observations of all runs back in row order and adds the
#      counts of the merged NOTEs ("Missing values were generated", ...).
#
# The rows of a run are chosen where the step's one reader hands them to the
# step (sas_rt_note_read() after a SET statement's data set options and
# WHERE, sas_rt_infile_open() for DATALINES records), through the run-time
# state: `rt$row_keep` the rows, `rt$row_n` the number of iterations.
#
# Steps that do not qualify keep the full re-run: any step that is not L1,
# a step that reads `_N_` in its vectorised code or calls a function with
# state across calls (random numbers, PRX), a step with more or other readers
# than one SET or one in-stream INPUT, an INPUT step without an output data
# set, a step that does not write one observation per iteration (a
# subsetting IF, DELETE; several records per iteration; checked at run time
# on both runs), a vectorised run that writes log lines (PUT).
# The full re-run is also kept below `sasonr.rerun_rows_min` iterations
# (default 64), where it costs less than the search.

# The functions whose values depend on earlier calls in the step.
rerun_rows_stateful <- "^sas_f_(ran|rand|normal|uniform|prx|call_)"

# The run-time helpers of the readers a qualifying step may call (the rows
# reach the step only through sas_rt_note_read() or sas_rt_infile_open()).
rerun_rows_readers <- c(
  "sas_rt_ds",
  "sas_rt_note_read",
  "sas_rt_set_reader",
  "sas_rt_set_next",
  "sas_rt_infile_open",
  "sas_rt_read_input",
  "sas_rt_input_stmt",
  "sas_rt_input_iter_end"
)

# The heads of the calls in `code` (names; `pkg::fn` as "pkg::fn") and the
# names of their arguments.  Walked with an explicit stack.
rerun_rows_calls <- function(code) {
  heads <- new.env(parent = emptyenv())
  args <- new.env(parent = emptyenv())
  stack <- as.list(code)
  n <- length(stack)
  while (n > 0L) {
    y <- stack[[n]]
    n <- n - 1L
    kids <- NULL
    if (is.call(y)) {
      h <- y[[1]]
      if (is.name(h)) {
        heads[[as.character(h)]] <- TRUE
      } else if (is.call(h) && identical(h[[1]], quote(`::`))) {
        heads[[paste0(as.character(h[[2]]), "::", as.character(h[[3]]))]] <- TRUE
      }
      for (a in names(y)[nzchar(names(y))]) {
        args[[a]] <- TRUE
      }
      # (not the formals of `function`, a pairlist with empty arguments)
      all <- as.list(y)
      keep <- logical(length(all))
      for (i in seq_along(all)) {
        keep[i] <- is.call(all[[i]]) || (typeof(all[[i]]) == "list" && !is.object(all[[i]]))
      }
      kids <- all[keep]
    } else if (typeof(y) == "list" && !is.object(y)) {
      kids <- y
    }
    m <- length(kids)
    if (m) {
      if (n + m > length(stack)) {
        length(stack) <- 2L * (n + m)
      }
      stack[n + seq_len(m)] <- kids
      n <- n + m
    }
  }
  list(heads = ls(heads, all.names = TRUE), args = ls(args, all.names = TRUE))
}

# Can the rows with an error of the vectorised step `tr` (level L1) be re-run
# alone with the row-by-row translation `tr3`?  The reader of each: "set" or
# "input", or NULL.
rerun_rows_reader <- function(tr, tr3) {
  if (!identical(tr$level, "L1") || isTRUE(tr$form)) {
    return(NULL)
  }
  v <- rerun_rows_calls(cg_exec(tr$exprs))
  r <- rerun_rows_calls(cg_exec(tr3$exprs))
  heads <- c(v$heads, r$heads)
  rt_calls <- heads[startsWith(heads, "sas_rt_")]
  # row positions (`_N_`, END=, the number of rows), functions with state,
  # other readers (MERGE, UPDATE, POINT=, hash objects, files)
  if (
    any(c("dplyr::row_number", "dplyr::n", "row_number") %in% v$heads) ||
      "end_var" %in% c(v$args, r$args) ||
      any(grepl(rerun_rows_stateful, heads)) ||
      any(
        grepl("reader|merge|update|point|hash|infile|input|read|_ds$", rt_calls) &
          !rt_calls %in% rerun_rows_readers
      )
  ) {
    return(NULL)
  }
  n_of <- function(code, f) {
    k <- 0L
    for (e in code) {
      k <- k + sum(all.names(e) == f)
    }
    k
  }
  ex <- cg_exec(tr$exprs)
  ex3 <- cg_exec(tr3$exprs)
  sets <- c(n_of(ex, "sas_rt_note_read"), n_of(ex3, "sas_rt_note_read"))
  infs <- c(n_of(ex, "sas_rt_infile_open"), n_of(ex3, "sas_rt_infile_open"))
  if (all(sets == 1L) && all(infs == 0L)) {
    return("set")
  }
  if (all(sets == 0L) && all(infs == 1L) && length(tr$outputs) > 0L) {
    return("input")
  }
  NULL
}

rerun_rows_min <- function() {
  n <- getOption("sasonr.rerun_rows_min") %||% Sys.getenv("SASONR_RERUN_ROWS_MIN")
  n <- suppressWarnings(as.integer(n))
  if (length(n) != 1L || is.na(n)) 64L else n
}

# The state a clean vectorised run leaves (rt_reset()), but for its places and
# reads.
rerun_rows_clean <- function(rt, env) {
  !isTRUE(rt$err) &&
    !length(rt$notes) &&
    !isTRUE(rt$mv_rerun) &&
    !length(rt$cat_warn) &&
    !isTRUE(rt$stop_step) &&
    !isTRUE(rt$stop_stmt) &&
    !isTRUE(rt$looping) &&
    !isTRUE(rt$flow_note) &&
    !isTRUE(rt$merge_repeats) &&
    !isTRUE(rt$errors_full) &&
    !length(rt$proc_notes) &&
    !length(rt$ods_notes) &&
    is.null(rt$print_n) &&
    !length(env$.log) &&
    !length(env$.lst) &&
    !length(env$.ods)
}

# One run of the translation `tr` on the iterations `keep` (all of them:
# NULL), staged: the frame of the run (outputs in its `work`), or NULL when
# it signalled a condition.  `probe`: a run of the search.
rerun_rows_eval <- function(eng, tr, keep, probe = FALSE) {
  rt <- eng$session$rt
  rt$prx <- list()
  rt$prx_site <- list()
  rt$row_keep <- keep
  # a run of the search needs only the flag of a data error, not its NOTEs
  rt$row_probe <- probe
  on.exit(
    {
      rt$row_keep <- NULL
      rt$row_probe <- NULL
    },
    add = TRUE
  )
  tryCatch(
    engine_eval(eng, tr, stage = TRUE),
    sasonr_step_exception = function(e) NULL,
    sasonr_unsupported = function(e) NULL
  )
}

# Search the `n` iterations of the vectorised step `tr` for the rows with a
# data error: the parts that meet one are split into `k` parts and run again
# (`known`: all rows together meet one).  A list of `bad` (the rows with an
# error, in order) and `clean` (the clean runs of the other rows: their rows,
# outputs and places); NULL when a run meets something else (a condition, an
# inexact missing-value count, log lines) or the search needs more runs than
# it is worth.
rerun_rows_find <- function(eng, tr, n, known = TRUE, k = 8L) {
  rt <- eng$session$rt
  bad <- logical(n)
  clean <- vector("list", 64L)
  nclean <- 0L
  # the search costs at most about what the row loop over a sixteenth of the
  # rows costs (a run of the vectorised code on a part costs about as much
  # as a few iterations of the row loop)
  probes <- max(32L, n %/% 16L)
  # parts that hold a row with an error, as c(first, last)
  todo <- list(c(1L, n))
  while (length(todo)) {
    # the runs still needed, at least: one per level of each part
    sizes <- vapply(todo, function(p) p[2] - p[1] + 1, 1)
    levels <- ifelse(sizes > 1, ceiling(log(sizes, k) - 1e-9), 0)
    if (sum(levels) > probes) {
      return(NULL)
    }
    part <- todo[[length(todo)]]
    todo[[length(todo)]] <- NULL
    m <- part[2] - part[1] + 1L
    if (m == 1L && known) {
      bad[part[1]] <- TRUE
      next
    }
    cuts <- unique(as.integer(round(seq(part[1] - 1L, part[2], length.out = min(k, m) + 1L))))
    found <- FALSE
    for (j in seq_len(length(cuts) - 1L)) {
      lo <- cuts[j] + 1L
      hi <- cuts[j + 1L]
      # the last part holds the error when the others do not
      if (j == length(cuts) - 1L && !found && known) {
        todo[[length(todo) + 1L]] <- c(lo, hi)
        next
      }
      probes <- probes - 1L
      if (probes < 0L) {
        return(NULL)
      }
      rows <- seq.int(lo, hi)
      env <- rerun_rows_eval(eng, tr, rows, probe = TRUE)
      if (is.null(env) || isTRUE(rt$mv_rerun) || !identical(rt$row_n, n)) {
        return(NULL)
      }
      if (isTRUE(rt$err)) {
        found <- TRUE
        todo[[length(todo) + 1L]] <- c(lo, hi)
        next
      }
      if (!rerun_rows_clean(rt, env)) {
        return(NULL)
      }
      outs <- lapply(
        stats::setNames(tr$outputs, tr$outputs),
        function(nm) get0(nm, envir = env$work, inherits = FALSE)
      )
      nclean <- nclean + 1L
      if (nclean > length(clean)) {
        length(clean) <- 2L * nclean
      }
      clean[[nclean]] <- list(rows = rows, outs = outs, places = log_places_save(rt))
    }
    known <- TRUE
  }
  list(bad = which(bad), clean = clean[seq_len(nclean)])
}

# Add the places of merged NOTEs `b` (a list by message id) to `a`.
rerun_rows_places <- function(a, b) {
  for (id in names(b)) {
    v <- b[[id]]
    if (identical(log_entry(id)$places, "counted")) {
      w <- a[[id]]
      for (key in names(v)) {
        w[key] <- (if (key %in% names(w)) w[[key]] else 0L) + v[[key]]
      }
      a[[id]] <- w
    } else {
      a[[id]] <- c(a[[id]], v)
    }
  }
  a
}

#' @noRd
# Re-run the rows with an error of the vectorised step `tr` with the
# row-by-row translation `tr3`.  `known`: the run of `tr` just met a data
# error on all rows (else its declared-input form did: `tr` runs on no rows
# first, for the number of iterations, and every part is searched).  The frame of the step as the row-by-row run of all rows leaves it
# (its outputs written to WORK), or NULL: then nothing was written and the
# caller re-runs the whole step.
rerun_rows <- function(eng, tr, tr3, known = TRUE) {
  if (isFALSE(getOption("sasonr.rerun_rows"))) {
    return(NULL)
  }
  kind <- rerun_rows_reader(tr, tr3)
  if (is.null(kind)) {
    return(NULL)
  }
  rt <- eng$session$rt
  # the number of iterations (a run on no rows, when the run that met the
  # error did not go through the reader)
  if (!known) {
    rerun_rows_eval(eng, tr, integer())
  }
  n <- rt$row_n
  if (is.null(n) || n < max(2L, rerun_rows_min())) {
    return(NULL)
  }
  found <- rerun_rows_find(eng, tr, n, known)
  bad <- found$bad
  if (!length(bad) || length(bad) == n) {
    return(NULL)
  }
  # the rows with an error, row by row
  env <- rerun_rows_eval(eng, tr3, bad)
  if (is.null(env) || !identical(rt$row_n, n)) {
    return(NULL)
  }
  outs <- list()
  for (nm in tr3$outputs) {
    b <- get0(nm, envir = env$work, inherits = FALSE)
    # one observation per iteration in each run
    if (is.null(b) || nrow(b) != length(bad)) {
      return(NULL)
    }
    parts <- c(list(b), lapply(found$clean, function(cl) cl$outs[[nm]]))
    rows <- c(list(bad), lapply(found$clean, `[[`, "rows"))
    if (any(vapply(parts, is.null, NA)) || !identical(vapply(parts, nrow, 1L), lengths(rows))) {
      return(NULL)
    }
    # the observations in row order, of the type of the row-by-row run's
    d <- tryCatch(
      vctrs::vec_slice(
        vctrs::vec_rbind(!!!parts, .ptype = vctrs::vec_ptype(b)),
        order(vctrs::vec_c(!!!rows), method = "radix")
      ),
      error = function(e) NULL
    )
    if (is.null(d)) {
      return(NULL)
    }
    outs[[nm]] <- d
  }
  # the run is kept: its leftover NOTEs (engine_eval() without staging), the
  # merged NOTEs of all runs, the observations read from all rows
  if (length(rt$notes) > 0) {
    log_buffer_add(env, if (rt_notes_on()) rt$notes else rt$notes[!startsWith(rt$notes, "NOTE")])
    rt$notes <- character()
  }
  places <- log_places_save(rt)
  for (cl in found$clean) {
    places <- rerun_rows_places(places, cl$places)
  }
  log_places_reset(rt, places)
  # the SET data set: all its observations were read
  if (kind == "set") {
    own <- which(!vapply(rt$reads, function(r) isTRUE(r$hash), NA))
    if (length(own) != 1L) {
      return(NULL)
    }
    rt$reads[[own]]$n <- n
  }
  for (nm in names(outs)) {
    assign(nm, outs[[nm]], envir = env$work)
    assign(nm, outs[[nm]], envir = eng$session$work)
  }
  env
}
