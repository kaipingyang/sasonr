# The layout of a step verb call in a script (sas_script()): the rules of the
# air formatter at line width 80 that cg_format() follows (codegen_format.R),
# extended to the three kinds of argument that only a script has:
# - the SAS text, `.sas_src = sas_src(lines, r"(...)")`;
# - the SQL text of sas_proc_sql() inside sas_proc_step(), a raw string;
# - the function of sas_data_step(), `\(work) {` ... `}`, its body laid out by
#   cg_format() for the column it starts in.
# A call that fits on one line stays on it. Otherwise `s |>` ends the first
# line and the verb follows on the next, indented, with one argument per line
# (`.sas_src` on a line of its own) and the closing parenthesis on a line of
# its own; an argument too long for its line is broken the same way. The lines
# of a raw string after its first are text and are never indented. The text
# parses to the same calls as the one-line form.

script_width <- 80L

# Lines of layout and, for each line, whether it continues a raw string.
sl_doc <- function(text, raw = rep(FALSE, length(text))) list(text = text, raw = raw)

sl_cat <- function(...) {
  ds <- list(...)
  sl_doc(unlist(lapply(ds, `[[`, "text")), unlist(lapply(ds, `[[`, "raw")))
}

sl_indent <- function(d, n) {
  at <- !d$raw & nzchar(d$text)
  d$text[at] <- paste0(strrep(" ", n), d$text[at])
  d
}

sl_prefix <- function(pre, d) {
  d$text[1] <- paste0(pre, d$text[1])
  d
}

sl_suffix <- function(d, s) {
  n <- length(d$text)
  d$text[n] <- paste0(d$text[n], s)
  d
}

# A raw string: `flat` (its one-line form, NA when it spans lines) and its lines.
sl_raw <- function(x) {
  # (the last line ends with `)"`, so strsplit() drops no empty line)
  lines <- strsplit(r_raw(x), "\n", fixed = TRUE)[[1]]
  raw <- c(FALSE, rep(TRUE, length(lines) - 1L))
  list(flat = if (length(lines) == 1L) lines else NA_character_, doc = sl_doc(lines, raw))
}

# The line numbers of a sas_src() call: `5L`, `2:6` or `c(2L, 4L)`.
sl_lines <- function(ln) {
  ln <- as.integer(ln)
  if (length(ln) == 1L) {
    paste0(ln, "L")
  } else if (identical(ln, seq.int(ln[1], ln[length(ln)]))) {
    paste0(ln[1], ":", ln[length(ln)])
  } else {
    paste0("c(", paste0(ln, "L", collapse = ", "), ")")
  }
}

# An argument value as the generated-code formatter takes it: a constant vector
# of more than one element becomes the c() call that its text is.
sl_value <- function(v) {
  if (is.character(v) && !length(v) && is.null(names(v))) {
    return(quote(character()))
  }
  if (is.atomic(v) && length(v) > 1L) {
    return(as.call(c(list(as.name("c")), as.list(v))))
  }
  if (is.call(v)) {
    parts <- as.list(v)
    for (k in seq_along(parts)[-1]) {
      if (!rlang::is_missing(parts[[k]])) {
        parts[k] <- list(sl_value(parts[[k]]))
      }
    }
    return(as.call(parts))
  }
  v
}

# A piece of a call: its one-line text (`flat`, NA when it cannot be on one
# line) and `render(col, tail, base)`, its lines starting at column `col` with
# `tail` characters after them, the later lines relative to column `base`.
sl_piece_lang <- function(v) {
  v <- sl_value(v)
  flat <- cg_flat(v)
  list(
    flat = flat,
    render = function(col, tail, base) sl_doc(cg_format(v, col, tail, base))
  )
}

sl_piece_raw <- function(x) {
  r <- sl_raw(x)
  list(flat = r$flat, render = function(col, tail, base) r$doc)
}

sl_piece_src <- function(lines, text, extra = list()) {
  lt <- sl_lines(lines)
  if (!is.character(text)) {
    tp <- sl_piece_lang(text)
    pieces_x <- lapply(extra, sl_piece_lang)
    pre_x <- if (length(extra)) paste0(names(extra), " = ") else character()
    return(list(
      flat = NA_character_,
      render = function(col, tail, base) {
        a_txt <- tp$render(base + 4L, 1L, base + 2L)
        args <- sl_doc(paste0(lt, ","))
        for (k in seq_along(pieces_x)) {
          a <- pieces_x[[k]]$render(base + 2L + nchar(pre_x[k]), 1L, base + 2L)
          args <- sl_cat(args, sl_suffix(sl_prefix(pre_x[k], a), ","))
        }
        sl_cat(sl_doc("sas_src("), sl_indent(sl_cat(args, a_txt), 2L), sl_doc(")"))
      }
    ))
  }
  # the program columns (sas_src() `col`, `places`) between the lines and the
  # text, each an argument of its own
  pre <- if (length(extra)) paste0(names(extra), " = ") else character()
  pieces <- lapply(extra, sl_piece_lang)
  r <- sl_raw(text)
  flat <- if (is.na(r$flat) || anyNA(vapply(pieces, `[[`, "", "flat"))) {
    NA_character_
  } else {
    paste0(
      "sas_src(",
      paste(c(lt, paste0(pre, vapply(pieces, `[[`, "", "flat")), r$flat), collapse = ", "),
      ")"
    )
  }
  list(
    flat = flat,
    render = function(col, tail, base) {
      if (!is.na(flat) && col + nchar(flat) + tail <= script_width) {
        return(sl_doc(flat))
      }
      args <- sl_doc(paste0(lt, ","))
      for (k in seq_along(pieces)) {
        a <- pieces[[k]]$render(base + 2L + nchar(pre[k]), 1L, base + 2L)
        args <- sl_cat(args, sl_suffix(sl_prefix(pre[k], a), ","))
      }
      sl_cat(sl_doc("sas_src("), sl_indent(sl_cat(args, r$doc), 2L), sl_doc(")"))
    }
  )
}

sl_piece_fn <- function(body, arg = "work") {
  list(
    flat = NA_character_,
    render = function(col, tail, base) {
      sl_cat(sl_doc(paste0("\\(", arg, ") {")), sl_indent(sl_doc(body), 2L), sl_doc("}"))
    }
  )
}

# The call `sas_proc_sql(sql, options = ...)` inside sas_proc_step(): its SQL
# text a raw string, its other arguments laid out as code.
sl_piece_sql <- function(v) {
  args <- as.list(v)[-1]
  nm <- names(args) %||% rep("", length(args))
  pieces <- lapply(seq_along(args), function(k) {
    if (k == 1L && !nzchar(nm[k]) && rlang::is_string(args[[k]])) {
      sl_piece_raw(args[[k]])
    } else {
      sl_piece_lang(args[[k]])
    }
  })
  pre <- ifelse(nzchar(nm), paste0(vapply(nm, cg_name, ""), " = "), "")
  flats <- vapply(pieces, `[[`, "", "flat")
  flat <- if (anyNA(flats)) {
    NA_character_
  } else {
    paste0("sas_proc_sql(", paste0(pre, flats, collapse = ", "), ")")
  }
  list(
    flat = flat,
    render = function(col, tail, base) {
      if (!is.na(flat) && col + nchar(flat) + tail <= script_width) {
        return(sl_doc(flat))
      }
      d <- sl_doc("sas_proc_sql(")
      for (k in seq_along(pieces)) {
        last <- k == length(pieces)
        a <- pieces[[k]]$render(base + 2L + nchar(pre[k]), if (last) 0L else 1L, base + 2L)
        a <- sl_prefix(pre[k], a)
        if (!last) {
          a <- sl_suffix(a, ",")
        }
        d <- sl_cat(d, sl_indent(a, 2L))
      }
      sl_cat(d, sl_doc(")"))
    }
  )
}

# The text of `s |> verb(...)` for the verb call `lang` (its first argument is
# the session `s`). `body`: the lines of the function of sas_data_step(),
# laid out for column script_body_col. `lead`: comment lines above the call.
script_text <- function(lang, body = NULL, lead = NULL) {
  if (is.call(lang) && identical(lang[[1]], as.name("if"))) {
    txt <- paste(deparse(lang, width.cutoff = 500L), collapse = "\n")
    return(cg_raw_expand(if (is.null(lead)) txt else paste(c(lead, txt), collapse = "\n")))
  }
  old <- cg_state$width
  cg_state$width <- script_width
  on.exit(cg_state$width <- old)
  verb <- as.character(lang[[1]])
  args <- as.list(lang)[-c(1L, 2L)]
  nm <- names(args) %||% rep("", length(args))
  pieces <- lapply(seq_along(args), function(k) {
    v <- args[[k]]
    if (identical(nm[k], ".sas_src") && is.call(v) && identical(v[[1]], as.name("sas_src"))) {
      a <- as.list(v)[-1L]
      named <- nzchar(names(a) %||% rep("", length(a)))
      sl_piece_src(a[!named][[1L]], a[!named][[2L]], a[named])
    } else if (
      identical(verb, "sas_proc_step") &&
        k == 1L &&
        is.call(v) &&
        identical(v[[1]], as.name("sas_proc_sql"))
    ) {
      sl_piece_sql(v)
    } else if (is.call(v) && identical(v[[1]], as.name("function")) && !is.null(body)) {
      sl_piece_fn(body, names(v[[2]])[1])
    } else {
      sl_piece_lang(v)
    }
  })
  pre <- ifelse(nzchar(nm), paste0(vapply(nm, cg_name, ""), " = "), "")
  flat <- vapply(seq_along(pieces), function(k) paste0(pre[k], pieces[[k]]$flat), "")
  ok <- !anyNA(vapply(pieces, `[[`, "", "flat"))
  one <- paste0("s |> ", verb, "(", paste(flat, collapse = ", "), ")")
  lines <- if (ok && nchar(one) <= script_width) {
    one
  } else {
    d <- sl_doc(c("s |>", paste0("  ", verb, "(")))
    for (k in seq_along(pieces)) {
      last <- k == length(pieces)
      a <- pieces[[k]]$render(4L + nchar(pre[k]), if (last) 0L else 1L, 4L)
      a <- sl_prefix(pre[k], a)
      if (!last) {
        a <- sl_suffix(a, ",")
      }
      d <- sl_cat(d, sl_indent(a, 4L))
    }
    sl_cat(d, sl_doc("  )"))$text
  }
  cg_raw_expand(paste(c(lead, lines), collapse = "\n"))
}

# The column where the body of the function of sas_data_step() starts.
script_body_col <- 6L

# The lines of the body of a DATA step function, laid out for its column in the
# script: the comment lines of the translation, then the code of each of its
# items (tr$items, from tr$disp). An item is laid out for line width 80 from
# column 0; when none of its lines is wider than the room in the body, laying
# it out again for that room gives the same lines (every part kept on one line
# still fits, and the broken parts break the same way), so only an item with a
# wider line is laid out again. A translation without these parts keeps its
# code text.
script_body_lines <- function(tr) {
  items <- tr$items
  disp <- tr$disp
  if (is.null(disp) || is.null(tr$header) || length(items) != length(disp)) {
    return(strsplit(paste(tr$code, collapse = "\n"), "\n", fixed = TRUE)[[1]])
  }
  width <- script_width - script_body_col
  be <- cg_backend(width = width)
  code <- lapply(seq_along(items), function(k) {
    lines <- strsplit(items[[k]], "\n", fixed = TRUE)[[1]]
    # (an item with a raw string: its lines after the first are data, kept
    # as one line each until the script is written)
    if (all(nchar(lines) <= width) && !grepl("r\"-*\\(", items[[k]])) {
      lines
    } else {
      cg_emit(be, disp[[k]])
    }
  })
  c(tr$header, unlist(code))
}

# The same for the function of the declared-input form (codegen_form.R).
script_form_body_lines <- function(form) {
  script_body_lines(list(header = form$header, items = form$items, disp = form$disp))
}
