# Internal macro processor (spec 30 Phase A, A3).
#
# MacroProcessor (R6, identity) owns the live environment-backed symbol table
# and working macro definition environment during a submission.  Its boundary
# values are one sas_symtab and one sas_macro_registry S7 value, refreshed at
# submission or expansion boundaries, never rebuilt per symbol write.
# Log messages are emitted as events: recorded here for the result and written
# to the log immediately by the adapter callback `mac_ctx()$on_log_event`.

#' @noRd
sas_macro_registry <- S7::new_class(
  "sas_macro_registry",
  package = "sasonr",
  properties = list(
    defs = S7::class_list
  ),
  validator = function(self) {
    n <- length(self@defs)
    if (n == 0L) {
      return(NULL)
    }
    nm <- names(self@defs)
    if (is.null(nm) || length(nm) != n || anyNA(nm) || any(!nzchar(nm)) || anyDuplicated(nm)) {
      return("Invalid sas_macro_registry: defs must have unique, non-empty string names")
    }
    NULL
  },
  constructor = function(defs = list()) {
    S7::new_object(S7::S7_object(), defs = defs)
  }
)

# Macro definition records of an environment as a sorted named list.
#' @noRd
macro_defs_from_env <- function(env) {
  nms <- sort(ls(env, all.names = TRUE), method = "radix")
  if (!length(nms)) {
    return(list())
  }
  defs <- mget(nms, envir = env, inherits = FALSE)
  names(defs) <- nms
  defs
}

# Local frame lists (name, vars env, computed_goto) from a sas_symtab value.
#' @noRd
symtab_frames_from_value <- function(st) {
  n <- length(st@locals)
  frames <- vector("list", n)
  for (k in seq_len(n)) {
    e <- new.env(parent = emptyenv())
    vals <- st@locals[[k]]
    if (length(vals)) {
      list2env(as.list(vals), envir = e)
    }
    frames[[k]] <- list(
      name = st@local_names[[k]],
      vars = e,
      computed_goto = isTRUE(st@computed_goto[[k]])
    )
  }
  frames
}

# Live macro environment built from the two session boundary values.
#' @noRd
mp_live_from_values <- function(st, reg) {
  live <- new_macro_session()
  symtab_env_apply(live$globals, st@globals)
  live$auto_unknown <- if (length(st@auto_unknown)) as.list(st@auto_unknown) else list()
  live$frames <- symtab_frames_from_value(st)
  if (length(reg@defs)) {
    list2env(reg@defs, envir = live$macros)
  }
  live
}

# Live macro environment of the active submission of `session` (or the active
# adapter context), NULL when no submission processor is running.
#' @noRd
mac_session_live <- function(session = NULL) {
  if (is.null(session) || is.null(session$rt) || !identical(.active$session, session)) {
    return(NULL)
  }
  ad <- session$rt$macro_ctx
  mp <- if (is.null(ad)) NULL else ad$macro_proc
  if (is.null(mp)) NULL else mp$live
}

# Emit a macro log event: record on the active processor (when any) and hand to
# the adapter event writer bound by log_bind_callbacks().  When no adapter
# writer is bound, deliver directly to the adapter callbacks that exist.
#' @noRd
mac_emit_log_event <- function(ev) {
  ad <- mac_ctx()
  mp <- ad$macro_proc
  if (!is.null(mp)) {
    mp$record_event(ev)
  }
  if (is.function(ad$on_log_event)) {
    ad$on_log_event(ev)
  } else if (identical(ev$kind, "put")) {
    cb <- ad$on_put
    if (is.function(cb)) {
      cb(ev$line)
    }
  }
  invisible()
}

# Scan `text` with `sink` recording events on `proc` (restores prior binding).
# With write_log FALSE events only accumulate on proc$event_list(), pure data.
#' @noRd
mp_scan_record <- function(proc, text, sink, mode, write_log = FALSE) {
  ad <- mac_ctx()
  old_mp <- ad$macro_proc
  ad$macro_proc <- proc
  on.exit(ad$macro_proc <- old_mp, add = TRUE)
  if (!isTRUE(write_log)) {
    old_cb <- ad$on_log_event
    old_put <- ad$on_put
    ad$on_log_event <- NULL
    ad$on_put <- NULL
    on.exit(
      {
        ad$on_log_event <- old_cb
        ad$on_put <- old_put
      },
      add = TRUE
    )
  }
  mp_scan(mp_src(text, line_of = TRUE), proc$live, sink, mode = mode)
}

# Internal macro processor (identity, mutable live environments).
#' @noRd
MacroProcessor <- R6::R6Class(
  "MacroProcessor",
  cloneable = FALSE,
  public = list(
    live = NULL,
    symtab = NULL,
    macros = NULL,
    text = NULL,
    mode = "code",
    ev_buf = NULL,
    ev_n = 0L,
    steps = NULL,
    step_i = 0L,

    initialize = function(symtab = NULL, macros = NULL, text = NULL, mode = "code") {
      if (is.null(macros)) {
        macros <- sas_macro_registry()
      } else if (is.list(macros) && !S7::S7_inherits(macros, sas_macro_registry)) {
        macros <- sas_macro_registry(defs = macros)
      }
      if (!S7::S7_inherits(macros, sas_macro_registry)) {
        rlang::abort("`macros` must be a sas_macro_registry value or NULL.", class = "sasonr_error")
      }
      if (is.null(symtab)) {
        live <- new_macro_session()
        if (length(macros@defs)) {
          list2env(macros@defs, envir = live$macros)
        }
        self$symtab <- mv_symtab_snapshot(live)
      } else {
        if (!is.character(symtab@globals)) {
          rlang::abort("`symtab` must be a sas_symtab value or NULL.", class = "sasonr_error")
        }
        live <- mp_live_from_values(symtab, macros)
        self$symtab <- symtab
      }
      self$live <- live
      self$macros <- macros
      self$text <- text
      self$mode <- mode
      self$ev_buf <- vector("list", 32L)
      self$ev_n <- 0L
      self$steps <- list()
      self$step_i <- 0L
      invisible(self)
    },

    # Record one event in the preallocated buffer (doubled when full).
    record_event = function(ev) {
      n <- self$ev_n + 1L
      if (n > length(self$ev_buf)) {
        length(self$ev_buf) <- 2L * length(self$ev_buf)
      }
      self$ev_buf[[n]] <- ev
      self$ev_n <- n
      invisible()
    },

    # Compact list of recorded events.
    event_list = function() {
      if (self$ev_n == 0L) list() else self$ev_buf[seq_len(self$ev_n)]
    },

    # Refresh boundary values from the live environments without invoking the
    # sas_symtab() constructor binding or mv_symtab_snapshot().  Returns them.
    sync = function() {
      p <- symtab_snapshot_props(self$live)
      self$symtab <- S7::set_props(
        self$symtab,
        globals = p$globals,
        locals = p$locals,
        local_names = p$local_names,
        computed_goto = p$computed_goto,
        auto_unknown = p$auto_unknown
      )
      self$macros <- S7::set_props(
        self$macros,
        defs = macro_defs_from_env(self$live$macros)
      )
      invisible(list(symtab = self$symtab, macros = self$macros))
    },

    # Apply symbol changes as plain values (spec 30 section 2).
    update = function(symputs = NULL, sqlobs = NULL, syserr = NULL, ...) {
      if (length(symputs)) {
        for (nm in names(symputs)) {
          v <- symputs[[nm]]
          if (!is.null(v)) {
            mv_symput(self$live, tolower(nm), as.character(v)[1L], NULL)
          }
        }
      }
      if (!is.null(sqlobs)) {
        mv_global_set(self$live, "sqlobs", as.character(sqlobs)[1L])
      }
      if (!is.null(syserr)) {
        mv_global_set(self$live, "syserr", as.character(syserr)[1L])
      }
      invisible(self)
    },

    # Next complete step of SAS text from input expanded without execution,
    # or NULL when no text remains (spec 30 section 2).  Step-by-step execution
    # in a session uses code_sink() with ad$exec between scanner pieces.
    next_step = function() {
      if (self$step_i >= length(self$steps)) {
        self$steps <- list()
        self$step_i <- 0L
        txt <- self$text
        if (is.null(txt) || !nzchar(txt)) {
          return(NULL)
        }
        self$text <- NULL
        sink <- str_sink()
        mp_scan_record(self, txt, sink, self$mode)
        self$steps <- mac_split_complete_steps(sink_text(sink))
      }
      if (length(self$steps) == 0L) {
        return(NULL)
      }
      k <- self$step_i + 1L
      out <- self$steps[[k]]
      self$step_i <- k
      out
    }
  )
)

# Split expanded text into non-blank pieces ending at RUN; or QUIT; outside
# quotes and comments (plus any trailing text).
#' @noRd
mac_split_complete_steps <- function(text) {
  cp <- utf8ToInt(text)
  n <- length(cp)
  if (n == 0L) {
    return(list())
  }
  out <- list()
  n_out <- 0L
  stmt_start <- 1L
  i <- 1L
  qchar <- 0L
  in_comment <- FALSE
  while (i <= n) {
    c <- cp[[i]]
    if (in_comment) {
      if (c == 42L && i < n && cp[[i + 1L]] == 47L) {
        in_comment <- FALSE
        i <- i + 2L
        next
      }
    } else if (qchar != 0L) {
      if (c == qchar) {
        qchar <- 0L
      }
    } else if (c == 47L && i < n && cp[[i + 1L]] == 42L) {
      in_comment <- TRUE
      i <- i + 2L
      next
    } else if (c == 34L || c == 39L) {
      qchar <- c
    } else if (c == 59L) {
      seg <- intToUtf8(cp[stmt_start:i])
      if (grepl("^[ \t\r\n]*[A-Za-z]", seg, perl = TRUE)) {
        w <- tolower(sub("^[ \t\r\n]*([A-Za-z]+).*$", "\\1", seg, perl = TRUE))
        if (w %in% c("run", "quit")) {
          piece <- trimws(intToUtf8(cp[seq_len(i)]))
          if (nzchar(piece)) {
            n_out <- n_out + 1L
            out[[n_out]] <- piece
          }
          stmt_start <- i + 1L
        }
      }
    }
    i <- i + 1L
  }
  tail_txt <- trimws(intToUtf8(cp[seq.int(stmt_start, n)]))
  if (nzchar(tail_txt)) {
    out[[n_out + 1L]] <- tail_txt
  }
  out
}

# Internal entry point wrapping macro expansion for callers without execution
# in between (spec 30 section 2; `macros` optional, default empty registry).
#' @noRd
sas_macro_expand <- function(
  text,
  symtab = NULL,
  macros = NULL,
  processor = NULL,
  mode = "code"
) {
  if (!rlang::is_string(text)) {
    rlang::abort("`text` must be one string.", class = "sasonr_error")
  }
  proc <- processor
  if (is.null(proc)) {
    proc <- MacroProcessor$new(symtab = symtab, macros = macros, text = text, mode = mode)
  }
  sink <- str_sink()
  mp_scan_record(proc, text, sink, mode)
  vals <- proc$sync()
  list(
    text = sink_text(sink),
    symtab = vals$symtab,
    macros = vals$macros,
    events = proc$event_list()
  )
}
