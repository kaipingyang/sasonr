# DATA step run-time helpers that write to the macro processor: CALL SYMPUT /
# SYMPUTX and CALL EXECUTE.  Engine code (macro layer), moved out of
# runtime.R unchanged (spec 04 section 4.7).

#' SYMGET runtime adapter
#'
#' Resolve the macro symbol table and pass the values of the requested names
#' to `sas_fn_symget()`, which keeps the name rules and the result.
#' @param name The macro variable name(s).
#' @param symtab The macro symbol table (a macro session or the values).
#' @param .at The source place.
#' @export
#' @keywords internal
sas_rt_symget <- function(name, symtab, .at = NULL) {
  if (!inherits(symtab, "sasonr_macro_session")) {
    return(sas_fn_symget(name, symtab, .at = .at))
  }
  keys <- tolower(chr_rtrim(auto_num_to_chr(name)))
  keys[is.na(keys)] <- ""
  values <- new.env(parent = emptyenv())
  for (k in unique(keys)) {
    if (!nzchar(k)) {
      next
    }
    v <- mv_get(symtab, k)
    if (!is.null(v)) {
      assign(k, v, envir = values)
    }
  }
  sas_fn_symget(name, values, .at = .at)
}

#' CALL SYMPUT / SYMPUTX
#' @export
#' @keywords internal
sas_rt_symput <- function(symtab, name, value, trim = TRUE, scope = NULL, .line = NULL) {
  rname <- if (trim) "symputx" else "symput"
  name <- sas_rt_chr_arg(name, rname, .line)
  value <- sas_rt_chr_arg(value, rname, .line)
  if (!is.null(scope)) {
    scope <- sas_rt_chr_arg(scope, rname, .line)
  }
  name <- strip_both(name)
  if (is.numeric(value)) {
    # SYMPUTX: integers keep every digit, other values BEST12.; SYMPUT: BEST12.
    value <- if (trim) {
      ifelse(
        !is.na(value) & value == trunc(value) & abs(value) < 1e15,
        sprintf("%.0f", value),
        sas_fmt_apply(value, 12L)
      )
    } else {
      sas_fmt_apply(value, 12L)
    }
  }
  if (trim) {
    value <- strip_both(value)
  }
  if (!is.null(scope)) {
    scope <- strip_both(scope)
  }
  for (i in seq_along(name)) {
    if (inherits(symtab, "sasonr_macro_session")) {
      mv_symput(symtab, name[i], value[i], scope[i])
    } else {
      assign(tolower(name[i]), value[i], envir = symtab)
    }
  }
  invisible(NULL)
}

#' CALL SYMDEL
#' @param symtab The macro symbol table.
#' @param name The macro variable name(s).
#' @param option `NULL` or `"NOWARN"`.
#' @param .line SAS source line for diagnostics.
#' @export
#' @keywords internal
sas_rt_symdel <- function(symtab, name, option = NULL, .line = NULL) {
  name <- sas_rt_chr_arg(name, "symdel", .line)
  if (!is.null(option)) {
    option <- sas_rt_chr_arg(option, "symdel", .line)
  }
  name <- strip_both(name)
  nowarn <- length(option) &&
    !is.na(option[1]) &&
    identical(toupper(strip_both(option[1])), "NOWARN")
  for (n in name) {
    n <- tolower(strip_both(n))
    if (!mv_valid_name(n)) {
      if (!nowarn) {
        mac_warn(paste0(
          "Attempt to delete macro variable ",
          toupper(n),
          " failed. Variable not found."
        ))
      }
      next
    }
    if (inherits(symtab, "sasonr_macro_session")) {
      mac_auto_write(symtab, n, "CALL SYMDEL")
      if (mv_global_del(symtab, n)) {
        mac_global_touch(symtab, n)
      } else if (!nowarn) {
        mac_warn(paste0(
          "Attempt to delete macro variable ",
          toupper(n),
          " failed. Variable not found."
        ))
      }
    } else if (exists(n, envir = symtab, inherits = FALSE)) {
      rm(list = n, envir = symtab)
    } else if (!nowarn) {
      mac_warn(paste0(
        "Attempt to delete macro variable ",
        toupper(n),
        " failed. Variable not found."
      ))
    }
  }
  invisible(NULL)
}

#' CALL EXECUTE
#'
#' Runs the macro code of its argument now (`%LET`, `%PUT`, macro calls) and
#' queues the text that results; the engine runs the queue after the DATA
#' step ends (engine_call_execute_drain()).  Returns the `%PUT` lines, which
#' go to the step's log buffer between its PUT lines.
#' @export
#' @keywords internal
sas_rt_call_execute <- function(symtab, value, .line = NULL) {
  if (!length(.line) || is.na(.line[1])) {
    .line <- NULL
  }
  if (!inherits(symtab, "sasonr_macro_session")) {
    abort_unsupported("CALL EXECUTE outside sas_run()", .line)
  }
  if (!is.character(value)) {
    abort_unsupported("CALL EXECUTE with a numeric argument (not supported)", .line)
  }
  value <- sub(" +$", "", value)
  puts_env <- new.env(parent = emptyenv())
  puts_env$n <- 0L
  macro <- grepl("[%&]", value)
  if (macro) {
    if (length(symtab$frames)) {
      abort_unsupported(
        "CALL EXECUTE with macro code in a step that a macro generated (not supported)",
        .line
      )
    }
    rt <- rt_diag()
    ad <- mac_ctx()
    old <- list(put = ad$on_put, warn = rt$on_warn, error = rt$on_error, note = rt$on_note)
    on.exit(
      {
        ad$on_put <- old$put
        rt$on_warn <- old$warn
        rt$on_error <- old$error
        rt$on_note <- old$note
      },
      add = TRUE
    )
    ad$on_put <- function(line) {
      puts_env$n <- puts_env$n + 1L
      puts_env[[as.character(puts_env$n)]] <- line
      invisible(line)
    }
    msg <- function(m, ...) {
      abort_unsupported(paste0("a macro message from the CALL EXECUTE argument (", m, ")"), .line)
    }
    rt$on_warn <- msg
    rt$on_error <- msg
    rt$on_note <- msg
    value <- withCallingHandlers(
      mp_scan_text(mp_src(value), symtab, mode = "code")$text,
      sasonr_macro_warning = function(w) msg(conditionMessage(w))
    )
    # the text the macro code generates starts at its first non-blank
    value <- sub("^[ \n\t]+", "", sub("[ \n\t]+$", "", value))
    if (grepl("\n", value)) {
      abort_unsupported(
        "CALL EXECUTE with macro code that generates more than one line (not supported)",
        .line
      )
    }
  } else if (!nzchar(value)) {
    abort_unsupported("CALL EXECUTE with a blank argument (not supported)", .line)
  }
  ad <- mac_ctx()
  ad$ce_queue_n <- (ad$ce_queue_n %||% 0L) + 1L
  ad$ce_queue[[ad$ce_queue_n]] <- value
  pn <- puts_env$n
  if (pn == 0L) {
    return(character())
  }
  as.character(unlist(mget(as.character(seq_len(pn)), envir = puts_env), use.names = FALSE))
}
