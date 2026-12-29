# The diagnostics sink of the function layer (ADR-003 step 2, spec 04
# section 4.7).
#
# Functions record the log entries of a data error through the
# sink `.fn_sink`, never through the engine:
#   - error(note = NULL): set `_ERROR_` only; a message is recorded by event();
#   - event(id, at = NULL, ...): record a message from the template table
#     R/fn_messages.R; the event owns the 1000-message limit and the
#     errors_full() check and returns whether the message was recorded;
#   - place(id, at, n): count a place of a merged NOTE ("math.failed",
#     "mv.generated"); `at` is c(line, column);
#   - place_check(at): the place written in the log (the program column on
#     a line with macro variable references); fails loud when a place cannot
#     be located (macro-generated text, CALL EXECUTE code);
#   - mv_count(.at, ..., .exact), mv_count1(.at, .exact), mv_rerun(): the
#     "Missing values were generated" counts (rows with a missing operand;
#     one row of the row loop; vectorised code that may over-count);
#   - approx(rt, feature): record an approximate feature once per
#     submission (TRUE when it was not yet recorded);
#   - errors_full(): the ERRORS= limit of PDV dumps was reached;
#   - state(), state_new(), bind(st), places(st, id): the diagnostic state
#     of the current call or step, a fresh state, binding one (returns the
#     old one) and the places of a merged NOTE kept in it;
#   - map_unique(x, f): f() applied once per distinct value of `x`.
#
# The default implementation below serves standalone calls (plain R, no
# session bound): each checked call (fn_layer_call()) binds a fresh state and
# turns what it recorded into `sasonr_data_error` warnings
# (fn_layer_data_errors()); the record of an unchecked internal call is
# dropped.  The engine installs its own implementation when it binds a
# session (sas_rt_active(), session.R: fn_sink_engine(), diag.R) and the
# default again when it unbinds: one list2env() per binding, nothing per call,
# no condition object on the hot path.

.fn_sink <- new.env(parent = emptyenv())

# The default (standalone) diagnostic state: the fields the function layer
# reads or writes.
fn_sink_state_new <- function() {
  st <- new.env(parent = emptyenv())
  st$err <- FALSE
  st$notes <- character()
  st$event_buf <- list()
  st$event_n <- 0L
  st$event_cap <- 0L
  st$places <- list()
  st$cat_warn <- list()
  st$stop_step <- FALSE
  st$prx <- list()
  st$prx_cache <- list()
  st
}

fn_sink_default_state <- function() .fn_state$diag %||% fn_sink_state_new()

fn_sink_default_event <- function(id, at = NULL, ...) {
  rec <- fn_message_record(id, at, list(...))
  st <- fn_sink_default_state()
  if (.fn_sink$errors_full() || length(st$notes) + (st$event_n %||% 0L) >= 1000L) {
    if (isTRUE(rec$info$sets_error)) {
      st$err <- TRUE
    }
    return(invisible(FALSE))
  }
  n <- (st$event_n %||% 0L) + 1L
  cap <- st$event_cap %||% 0L
  if (n > cap) {
    cap <- max(16L, cap * 2L)
    length(st$event_buf) <- cap
    st$event_cap <- cap
  }
  st$event_buf[[n]] <- rec
  st$event_n <- n
  if (isTRUE(rec$info$sets_error)) {
    st$err <- TRUE
  }
  invisible(TRUE)
}

fn_sink_default_place <- function(id, line = NULL, col = NULL, n = 1L, at = c(line, col)) {
  st <- fn_sink_default_state()
  key <- if (length(at) >= 2L && !anyNA(at[1:2])) {
    sprintf("%d:%d", as.integer(at[[1L]]), as.integer(at[[2L]]))
  } else {
    "-"
  }
  v <- st$places[[id]]
  v[key] <- (if (key %in% names(v)) v[[key]] else 0L) + as.integer(n)
  st$places[[id]] <- v
  invisible()
}

fn_sink_default <- list(
  engine = function() FALSE,
  error = function(note = NULL) {
    st <- fn_sink_default_state()
    st$err <- TRUE
    invisible()
  },
  event = fn_sink_default_event,
  place = fn_sink_default_place,
  place_check = function(at) at,
  mv_count = function(.at, ..., .exact = TRUE) {
    args <- list(...)
    n <- max(lengths(args))
    if (n == 0) {
      return(invisible())
    }
    k <- sum(Reduce(`|`, lapply(args, function(x) rep_len(is.na(x), n))))
    if (k > 0) {
      fn_sink_default_place("mv.generated", at = .at, n = k)
    }
    invisible()
  },
  mv_count1 = function(.at, .exact) fn_sink_default_place("mv.generated", at = .at),
  mv_rerun = function() invisible(),
  approx = function(rt, feature) TRUE,
  errors_full = function() FALSE,
  state = fn_sink_default_state,
  state_new = fn_sink_state_new,
  bind = function(st) {
    old <- .fn_state$diag
    .fn_state$diag <- st
    invisible(old)
  },
  mark = function() fn_dd_state(fn_sink_default_state()),
  rewind = function(mark) fn_dd_restore(fn_sink_default_state(), mark),
  places = function(st, id) st$places[[id]],
  map_unique = function(x, f) f(x)
)

# Install the sink `impl` (a list of the functions above; NULL: the default).
fn_sink_use <- function(impl = NULL) {
  list2env(impl %||% fn_sink_default, envir = .fn_sink)
  invisible()
}

fn_sink_use()

fn_sink_mark <- function() .fn_sink$mark()

fn_sink_rewind <- function(mark) .fn_sink$rewind(mark)

# The NOTE texts of the function layer --------------------------------------------

at_text <- function(.at) {
  if (is.null(.at) || length(.at) < 2 || anyNA(.at)) {
    return("")
  }
  .at <- .fn_sink$place_check(.at)
  sprintf(" at line %d column %d", as.integer(.at[1]), as.integer(.at[2]))
}

arg_ord <- c("first", "second", "third", "fourth", "fifth")

# A character argument in an invalid-argument NOTE: at most 12 characters are
# shown ("'abababababab'[12 of 200 characters shown]").  Vectorised.
note_chr <- function(v, trim = TRUE) {
  t <- if (trim) chr_rtrim(v) else v
  out <- paste0("'", ifelse(nzchar(t), gsub("'", "''", t, fixed = TRUE), " "), "'")
  long <- which(nchar(t) > 12)
  if (length(long)) {
    out[long] <- sprintf(
      "'%s'[12 of %d characters shown]",
      substr(t[long], 1L, 12L),
      nchar(v[long])
    )
  }
  out
}

# The invalid-argument NOTEs of several calls at once, in row order, as
# note_invalid_arg() writes them one call at a time: `argn` per call 0 (the
# NOTE "Invalid argument to function F(...)") or the number of the invalid
# argument (the numbered NOTE); `cols`: the argument values, one vector per
# argument and one element per call.  Each call counts as a place where a
# mathematical operation could not be performed and sets `_ERROR_`;
# the sink keeps at most 1000 NOTEs.
note_invalid_rows <- function(fname, argn, .at, cols) {
  k <- length(argn)
  if (!k) {
    return(invisible())
  }
  vals <- lapply(cols, function(v) {
    # each distinct value written once
    if (is.character(v)) {
      .fn_sink$map_unique(v, note_chr)
    } else {
      .fn_sink$map_unique(v, function(u) trimws(sas_fmt_best(u, 12L)))
    }
  })
  call <- paste0(toupper(fname), "(", do.call(paste, c(vals, sep = ",")), ")")
  .fn_sink$place("math.failed", at = .at, n = k)
  for (s in seq_len(k)) {
    ok <- if (argn[s] == 0L) {
      .fn_sink$event("fn.invalid_arg", at = .at, call = call[s])
    } else {
      .fn_sink$event(
        "fn.invalid_argn",
        at = .at,
        argn = as.integer(argn[s]),
        call = call[s]
      )
    }
    if (!ok) {
      break
    }
  }
  invisible()
}

# `args`/`bad`: the argument values and the failing elements; the NOTE shows
# the arguments of the failing call, e.g. "Invalid argument to function LOG(-1)".
note_invalid_arg <- function(
  fname,
  argn = NULL,
  .at = NULL,
  args = NULL,
  bad = NULL,
  numbered = FALSE,
  math = TRUE,
  trim = TRUE
) {
  if (numbered) {
    # "NOTE: Argument 2 to function SCAN('a b c',0) at line 3 column 7 is invalid."
    i <- if (is.null(bad)) 1L else which(bad)[1]
    vals <- vapply(
      args,
      function(a) {
        v <- a[min(i, length(a))]
        if (is.character(v)) note_chr(v, trim) else trimws(sas_fmt_best(v, 12L))
      },
      ""
    )
    if (math) {
      .fn_sink$place("math.failed", at = .at, n = sum(bad %||% TRUE))
    }
    return(.fn_sink$event(
      "fn.invalid_argn",
      at = .at,
      argn = as.integer(argn),
      call = paste0(toupper(fname), "(", paste(vals, collapse = ","), ")")
    ))
  }
  call <- toupper(fname)
  if (!is.null(args)) {
    i <- if (is.null(bad)) 1L else which(bad)[1]
    vals <- vapply(
      args,
      function(a) {
        v <- a[min(i, length(a))]
        if (is.null(v) || length(v) == 0) {
          ""
        } else if (is.character(v)) {
          note_chr(v, trim)
        } else {
          trimws(sas_fmt_best(v, 12L))
        }
      },
      ""
    )
    call <- paste0(call, "(", paste(vals, collapse = ","), ")")
    # the failed call also counts as a place where a mathematical operation
    # could not be performed (summary NOTE at the end of the step)
    if (math) .fn_sink$place("math.failed", at = .at, n = sum(bad %||% TRUE))
  }
  if (is.null(argn)) {
    .fn_sink$event("fn.invalid_arg", at = .at, call = call)
  } else {
    .fn_sink$event("fn.invalid_what", at = .at, argn = as.integer(argn), call = call)
  }
}

# Overflow and similar: counted per place, reported at the end of the step.
note_math <- function(.at = NULL, n = 1L) {
  .fn_sink$error()
  .fn_sink$place("math.failed", at = .at, n = n)
}

# Whether mv_count1() can count place `.at`: two whole numbers, the column
# below 2^20.
mv_at_ok <- function(.at) {
  length(.at) == 2L &&
    is.numeric(.at) &&
    !anyNA(.at) &&
    .at[[2L]] >= 0 &&
    .at[[2L]] < 1048576 &&
    .at[[1L]] >= 0
}

# A function-layer step exception: the engine catches this same condition
# class in engine_step_exception().  It lives in the fn layer so fn_policy.R
# does not call the engine's step_exception.R.
fn_step_exception <- function(.at = NULL) {
  rlang::abort(
    "step exception",
    class = c("sasonr_step_exception", "sasonr_error"),
    sas_line = .at[1] %||% NULL
  )
}
