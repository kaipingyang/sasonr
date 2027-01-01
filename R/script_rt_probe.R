# sas_translate() (spec 20, D12/Q3): DATA steps that read a macro variable
# known only at run time (INTO:) as a value.
#
# The macro processor passes a reference `&name` to such a variable in open
# code (outside a quoted string) on as a probe, a numeric constant no program
# writes (mv_rt_probe()).  A chunk with probes is translated when
#
# * its program lines hold one DATA step alone, without macro statements, in
#   open code outside PROC SQL and PROC DATASETS (as script_defer_chunk());
# * every probe stands once, as a value of an ARRAY initial value list or of
#   an IN list (no sign, range or iterator next to it), and the step parses;
# * the translation gives one DATA step node, and every probe in its code
#   becomes a run-time read of the variable's value, sas_macro_symget_num(): no
#   probe and no number derived from one is left in the script text.
#
# The node's SAS text is then the program text (the references unresolved),
# resolved by the macro processor when the script runs (sas_src(macro =
# TRUE)): the step's attributes, log and row-by-row re-run come from the
# values of that run.  Any other chunk with probes is kept as SAS text
# (script_defer_chunk()), as a chunk that reads such a variable otherwise.

# The probes in chunk `text` (probe text -> variable name), taken out of the
# pending ones.
script_rt_chunk_probes <- function(eng, text) {
  ad <- mac_ctx()
  if (!length(ad$rt_probes)) {
    return(character())
  }
  pr <- do.call(c, ad$rt_probes)
  hit <- vapply(names(pr), function(p) grepl(p, text, fixed = TRUE), NA)
  ad$rt_probes <- ad$rt_probes[!hit]
  pr[hit]
}

script_rt_probe_exec <- function(eng, text, line, probes) {
  why_rest <- "the macro code from here on depends on values known only at run time (INTO:)"
  why <- "the step reads a macro variable known only at run time (INTO:)"
  pc <- script_rt_probe_check(eng, text, line, probes)
  if (is.null(pc)) {
    script_defer_chunk(eng, text, line, why = why, why_rest = why_rest)
    return(invisible())
  }
  script_open_code(eng, text, line)
  n_script <- length(eng$script)
  n_steps <- length(eng$steps)
  n_err <- length(eng$step_errors)
  # (an R error of the translation with probes: the chunk is kept)
  done <- tryCatch(
    {
      engine_exec_chunk(eng, text, line)
      TRUE
    },
    sasonr_unsupported = function(e) FALSE,
    error = function(e) FALSE
  )
  ok <- done &&
    length(eng$step_errors) == n_err &&
    script_rt_probe_node(eng, n_script, probes, pc)
  if (!ok) {
    eng$script <- eng$script[seq_len(n_script)]
    eng$steps <- eng$steps[seq_len(n_steps)]
    script_defer_chunk(eng, text, line, why = why, why_rest = why_rest)
  }
  invisible()
}

# The program lines of the chunk and the place of each probe ("array" or
# "in"), or NULL when the chunk is not translated.
script_rt_probe_check <- function(eng, text, line, probes) {
  ses <- eng$session$macro
  if (
    length(ses$frames) ||
      isTRUE(eng$sql_open) ||
      !is.null(eng$dd_line) ||
      script_has_call_execute(text)
  ) {
    return(NULL)
  }
  ct <- chunk_lex_first(eng, text)
  if (is.null(ct) || !nrow(ct)) {
    return(NULL)
  }
  src <- eng$program$lines
  first <- line + ct$line[1] - 1L
  last <- line + mp_count_nl(text)
  if (last > length(src)) {
    return(NULL)
  }
  ptok <- tryCatch(sas_lex(paste(src[first:last], collapse = "\n")), error = function(e) NULL)
  head <- if (is.null(ptok) || !nrow(ptok)) "" else tolower(ptok$value[1])
  is_data <- identical(head, "data") && script_lines_alone(ptok, "data")
  is_report <- identical(head, "proc") &&
    nrow(ptok) > 1L &&
    identical(tolower(ptok$value[2]), "report") &&
    script_lines_alone(ptok, "proc")
  if (
    is.null(ptok) ||
      !nrow(ptok) ||
      any(ptok$type == "macro") ||
      !(is_data || is_report)
  ) {
    return(NULL)
  }
  kinds <- script_rt_probe_places(ct, names(probes))
  if (is.null(kinds)) {
    return(NULL)
  }
  if (is.null(tryCatch(sas_parse(text), error = function(e) NULL))) {
    return(NULL)
  }
  list(first = first, last = last, kinds = kinds)
}

# "array" or "in" for each probe of `pr` in tokens `tok`, NULL when one of
# them is not a value of an ARRAY initial value list or of an IN list.
script_rt_probe_places <- function(tok, pr) {
  n <- nrow(tok)
  type <- tok$type
  low <- tolower(tok$value)
  # the neighbours of a value in such a list
  near <- c("lparen", "rparen", "comma", "num", "str", "dot")
  kinds <- character()
  for (p in pr) {
    # a marker in a double-quoted string (a string constant of the step)
    if (startsWith(p, "\001")) {
      if (sum(type == "str" & grepl(p, tok$value, fixed = TRUE)) != 1L) {
        return(NULL)
      }
      kinds[[p]] <- "str"
      next
    }
    k <- which(type == "num" & tok$value == p)
    if (length(k) != 1L || k < 2L || k >= n || !type[k - 1L] %in% near || !type[k + 1L] %in% near) {
      return(NULL)
    }
    # the parenthesis that opens the list
    depth <- 0L
    o <- NA_integer_
    for (j in rev(seq_len(k - 1L))) {
      if (type[j] == "semi") {
        break
      }
      if (type[j] == "rparen") {
        depth <- depth + 1L
      } else if (type[j] == "lparen") {
        if (depth == 0L) {
          o <- j
          break
        }
        depth <- depth - 1L
      }
    }
    if (is.na(o)) {
      return(NULL)
    }
    s <- o
    while (s > 1L && type[s - 1L] != "semi") {
      s <- s - 1L
    }
    kind <- if (identical(low[s], "array") && o > s + 2L) {
      "array"
    } else if (o > 1L && type[o - 1L] == "name" && low[o - 1L] == "in") {
      "in"
    }
    if (is.null(kind)) {
      return(NULL)
    }
    kinds[[p]] <- kind
  }
  kinds
}

# The node the chunk recorded, its probes made run-time reads and its SAS
# text the program text; FALSE when that is not possible.
script_rt_probe_node <- function(eng, n_script, probes, pc) {
  m <- length(eng$script) - n_script
  if (m != 1L) {
    return(FALSE)
  }
  nd <- eng$script[[n_script + 1L]]
  is_data <- identical(nd$type, "data")
  is_report <- identical(nd$type, "proc") && identical(nd$name, "report")
  if (!(is_data || is_report) || is.null(nd$tr) || isTRUE(nd$check)) {
    return(FALSE)
  }
  seen <- new.env(parent = emptyenv())
  tr <- if (is_data) {
    tryCatch(
      rt_probe_walk(nd$tr, probes, pc$kinds, seen),
      error = function(e) NULL
    )
  } else {
    NULL
  }
  if (is_report) {
    nd$conv <- NULL
    nd$sas <- sub("[[:space:]]+$", "", paste(eng$program$lines[pc$first:pc$last], collapse = "\n"))
    nd$line <- pc$first
    nd$col <- 1L
    nd$src_col <- NULL
    nd$places <- NULL
    nd$macro_src <- TRUE
    sn <- tryCatch(script_node(nd, "static"), error = function(e) NULL)
    if (is.null(sn) || is.null(sn$lang)) {
      return(FALSE)
    }
    walked <- tryCatch(
      rt_probe_walk(sn$lang, probes, pc$kinds, seen),
      error = function(e) NULL
    )
    if (is.null(walked) || !setequal(ls(seen), names(probes))) {
      return(FALSE)
    }
    nd$probe_lang <- walked
    eng$script[[n_script + 1L]] <- nd
    return(TRUE)
  }
  if (is.null(tr) || !setequal(ls(seen), names(probes))) {
    return(FALSE)
  }
  src <- eng$program$lines
  nd$tr <- tr
  nd$sas_check <- nd$sas_check %||% nd$sas
  # (the program text from here on: script_macro_src_check() leaves it)
  nd$conv <- NULL
  nd$sas <- sub("[[:space:]]+$", "", paste(src[pc$first:pc$last], collapse = "\n"))
  nd$line <- pc$first
  nd$col <- 1L
  nd$src_col <- NULL
  nd$places <- NULL
  nd$macro_src <- TRUE
  # the script text of the node: no probe, no number of that size
  txt <- tryCatch(
    {
      sn <- script_node(nd, "static")
      # (the procedure form: its function is checked against the
      # translation of the text resolved when it runs, ds_form_same_fn_values())
      if (!any(c("set", "merge") %in% names(sn$lang))) {
        stop("not the procedure form")
      }
      paste(c(sn$text, deparse(sn$lang)), collapse = "\n")
    },
    error = function(e) NULL
  )
  if (
    is.null(txt) || grepl("[0-9]e-(29[0-9]|3[0-2][0-9])", txt) || grepl("\001", txt, fixed = TRUE)
  ) {
    return(FALSE)
  }
  # a string's length taken from a marker (4000 blanks and more): a length
  # that depends on the value
  if (any(pc$kinds == "str")) {
    lens <- unlist(lapply(nd$tr$outputs, function(o) eng$session$meta[[o]]@lengths))
    big <- suppressWarnings(as.numeric(regmatches(txt, gregexpr("[0-9]{4,}", txt))[[1]]))
    if (any(lens >= 4000, na.rm = TRUE) || any(big >= 4000, na.rm = TRUE)) {
      return(FALSE)
    }
  }
  eng$script[[n_script + 1L]] <- nd
  TRUE
}

# `x` (the translation of a step: lists, calls, functions) with each probe in
# its code the call that reads the variable's value: in the value list of
# sas_in() any number of values, elsewhere exactly one.  `seen` collects the
# probes replaced.
rt_probe_walk <- function(x, probes, kinds, seen) {
  if (is.function(x) && !is.primitive(x)) {
    body(x) <- rt_probe_lang(body(x), probes, kinds, seen, FALSE)
    return(x)
  }
  if (is.call(x)) {
    return(rt_probe_lang(x, probes, kinds, seen, FALSE))
  }
  # (lists with a class too: the layout pieces of the code, cg_pipe ...)
  if (is.list(x) && !is.data.frame(x)) {
    for (i in seq_along(x)) {
      if (!is.null(x[[i]])) {
        x[[i]] <- rt_probe_walk(x[[i]], probes, kinds, seen)
      }
    }
  }
  x
}

rt_probe_lang <- function(e, probes, kinds, seen, in_set) {
  if (is.character(e) && length(e) == 1L && !is.na(e) && grepl("\001Mv", e, fixed = TRUE)) {
    return(rt_probe_chr(e, probes, seen))
  }
  if (is.double(e) && length(e) && is.null(attributes(e))) {
    txt <- sprintf("%.6e", e)
    hit <- txt %in% names(probes)
    if (!any(hit)) {
      return(e)
    }
    hit[hit] <- e[hit] == as.numeric(txt[hit])
    parts <- lapply(seq_along(e), function(i) {
      if (!hit[i]) {
        return(e[[i]])
      }
      p <- txt[[i]]
      assign(p, TRUE, envir = seen)
      if (in_set && identical(kinds[[p]], "in")) {
        rlang::call2("sas_macro_symget_num", probes[[p]])
      } else {
        rlang::call2("sas_macro_symget_num", probes[[p]], n = 1L)
      }
    })
    return(if (length(e) == 1L) parts[[1]] else rlang::call2("c", !!!parts))
  }
  if (is.call(e)) {
    head <- e[[1]]
    set_arg <- is.symbol(head) && identical(as.character(head), "sas_in")
    for (i in seq_along(e)) {
      if (identical(e[[i]], quote(expr = ))) {
        next
      }
      el <- e[[i]]
      if (is.null(el)) {
        next
      }
      # the values of sas_in(x, c(...)): a vector constant or a c() call
      sub_set <- set_arg &&
        i == 3L ||
        in_set && is.symbol(head) && identical(as.character(head), "c")
      e[[i]] <- rt_probe_lang(el, probes, kinds, seen, sub_set)
    }
    return(e)
  }
  if (is.pairlist(e) && length(e)) {
    for (i in seq_along(e)) {
      if (identical(e[[i]], quote(expr = )) || is.null(e[[i]])) {
        next
      }
      e[[i]] <- rt_probe_lang(e[[i]], probes, kinds, seen, FALSE)
    }
  }
  e
}

# String constant `x` with probe markers (rt_probe_str()): the string built
# when the step runs, paste0() of its pieces and the values sas_macro_symget()
# reads.  A marker that is not whole (its blanks cut, its case changed) stays
# and keeps the chunk as SAS text.
rt_probe_chr <- function(x, probes, seen) {
  strs <- names(probes)[startsWith(names(probes), "\001")]
  parts <- list(x)
  for (p in strs) {
    out <- list()
    for (piece in parts) {
      if (!is.character(piece) || !grepl(p, piece, fixed = TRUE)) {
        out <- c(out, list(piece))
        next
      }
      bits <- strsplit(piece, p, fixed = TRUE)[[1]]
      # (strsplit() drops an empty last piece)
      n_hit <- (nchar(piece) - nchar(gsub(p, "", piece, fixed = TRUE))) / nchar(p)
      length(bits) <- n_hit + 1L
      bits[is.na(bits)] <- ""
      call <- rlang::call2("sas_macro_symget", probes[[p]])
      assign(p, TRUE, envir = seen)
      for (j in seq_along(bits)) {
        if (nzchar(bits[[j]])) {
          out <- c(out, list(bits[[j]]))
        }
        if (j <= n_hit) {
          out <- c(out, list(call))
        }
      }
    }
    parts <- out
  }
  if (length(parts) == 1L) parts[[1]] else rlang::call2("paste0", !!!parts)
}
