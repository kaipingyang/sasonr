# DATA step runtime helpers (core).
#
# These helpers implement DATA step statements and generated-code runtime for
# features that are not SAS value semantics.  They moved out of the
# function-layer files (spec 23 row 3).

#' EXIST runtime adapter
#'
#' Ask the function layer for EXIST() and answer membership from the step's
#' WORK (or the SASHELP directory), preserving the library rules of the core.
#' @param name,type EXIST() arguments.
#' @param work The step's WORK environment (or view).
#' @param .at The source place.
#' @export
#' @keywords internal
sas_rt_exist <- function(name, type = NULL, work = NULL, .at = NULL) {
  sas_fn_exist(
    name,
    type,
    members = function(member, type) {
      dot <- regexpr(".", member, fixed = TRUE)
      lib <- substr(member, 1L, dot - 1L)
      mem <- substr(member, dot + 1L, nchar(member))
      if (identical(lib, "WORK")) {
        if (is.null(work)) {
          abort_unsupported("EXIST() outside a DATA step environment")
        }
        return(tolower(mem) %in% tolower(work_view_names(work)))
      }
      if (identical(lib, "SASHELP")) {
        if (fn_sashelp_has(mem)) {
          return(TRUE)
        }
        abort_unsupported(paste0(
          "EXIST('SASHELP.",
          toupper(mem),
          "'): the member is not in the SASHELP directory ",
          "(EXIST cannot tell whether it is a SASHELP member)"
        ))
      }
      abort_unsupported(paste0(
        "EXIST('",
        toupper(lib),
        ".",
        toupper(mem),
        "') for a library other than WORK or SASHELP (not supported)"
      ))
    },
    .at = .at
  )
}

#' Text written by PUT for one value (list or named output)
#' @export
#' @keywords internal
sas_rt_put_value <- function(value, fmt = NULL) {
  # list and named output write character values without leading blanks
  if (is.character(value)) {
    out <- strip_both(sas_fmt_apply(value, fmt))
    # a blank character value is written as one blank (a direct PUT of a
    # blank character variable writes a blank, then the item's blank)
    out[!nzchar(out)] <- " "
    return(out)
  }
  trimws(sas_fmt_apply(value, fmt))
}

#' @export
sas_rt_put_named <- function(name, value, fmt = NULL) {
  if (length(value) == 0) {
    return(character())
  }
  out <- sas_rt_put_value(value, fmt)
  # a blank character value is written as one blank ("r=  next=...")
  if (is.character(value)) {
    out[!nzchar(out)] <- " "
  }
  paste0(name, "=", out)
}

#' Assemble one PUT line per row
#' @export
#' @keywords internal
sas_rt_put_line <- function(..., .lit = NULL, .ls = rt_linesize(), .file = FALSE, .line = NULL) {
  parts <- list(...)
  if (length(parts) == 0) {
    return("")
  }
  if (any(lengths(parts) == 0)) {
    return(character())
  }
  # List output writes a blank after each value; literals add none.
  lit <- .lit %||% rep(FALSE, length(parts))
  parts <- Map(function(p, l) if (l) p else paste0(p, " "), parts, lit)
  line <- rlang::exec(paste0, !!!unname(parts))
  if (any(nchar(line) > .ls)) {
    # the log line size is 132 (a FILE: its LRECL): an item that does not fit starts a new line
    npart <- length(parts)
    line <- vapply(
      seq_along(line),
      function(i) {
        out <- character(npart + 1L)
        cur <- character(npart)
        k <- 0L
        m <- 0L
        cur_n <- 0L
        for (j in seq_len(npart)) {
          t <- rep_len(parts[[j]], length(line))[i]
          if (cur_n > 0L && cur_n + nchar(chr_rtrim(t)) > .ls) {
            k <- k + 1L
            out[k] <- chr_rtrim(paste(cur[seq_len(m)], collapse = ""))
            m <- 0L
            cur_n <- 0L
          }
          m <- m + 1L
          cur[m] <- t
          cur_n <- cur_n + nchar(t)
        }
        k <- k + 1L
        out[k] <- chr_rtrim(paste(cur[seq_len(m)], collapse = ""))
        paste(out[seq_len(k)], collapse = "\n")
      },
      ""
    )
    # a FILE record still longer than LRECL (one item wider than the record) is
    # split across records by SAS; that is not implemented yet
    if (.file && any(nchar(chr_rtrim(unlist(strsplit(line, "\n", fixed = TRUE)))) > .ls)) {
      abort_unsupported_construct("PUT item longer than the FILE LRECL", .line)
    }
    # the log: a PUT of one item wider than LINESIZE is cut every LINESIZE
    # characters (for one item; after other items it is not)
    if (!.file && length(parts) == 1L) {
      line <- vapply(
        line,
        function(l) {
          l <- chr_rtrim(l)
          if (nchar(l) <= .ls) {
            return(l)
          }
          paste(
            substring(
              l,
              seq(1L, nchar(l), by = .ls),
              pmin(seq(1L, nchar(l), by = .ls) + .ls - 1L, nchar(l))
            ),
            collapse = "\n"
          )
        },
        "",
        USE.NAMES = FALSE
      )
    }
  }
  chr_rtrim(line)
}

#' PUT lines kept where the statement stands (L2)
#'
#' A PUT statement before other statements of a vectorised step: the
#' pipeline computes its line in column `col` and `sas_rt_put_keep()` keeps
#' the lines of the rows where it runs (`guard`), with their row number `.r`,
#' then drops the column. `sas_rt_put_flush()` returns every kept line in row
#' order, the lines of one row in statement order.
#' @param df The data of the step at the PUT statement.
#' @param puts The result of `sas_rt_put_new()`.
#' @param col The name of the line column.
#' @param guard NULL or the name of the logical guard column.
#' @export
#' @keywords internal
sas_rt_put_new <- function() {
  puts <- new.env(parent = emptyenv())
  puts$r <- list()
  puts$text <- list()
  puts
}

#' @rdname sas_rt_put_new
#' @export
sas_rt_put_keep <- function(df, puts, col, guard = NULL) {
  n <- nrow(df)
  text <- df[[col]]
  if (length(text) != n) {
    text <- rep_len(text, n)
  }
  r <- df$.r
  if (!is.null(guard)) {
    on <- which(sas_true(df[[guard]]))
    text <- text[on]
    r <- r[on]
  }
  env_append(puts, "r", r)
  env_append(puts, "text", as.character(text))
  df[[col]] <- NULL
  df
}

#' @rdname sas_rt_put_new
#' @export
sas_rt_put_flush <- function(puts) {
  r <- vctrs::list_unchop(puts$r, ptype = integer())
  text <- vctrs::list_unchop(puts$text, ptype = character())
  # stable: the parts were kept in statement order
  out <- text[order(r, method = "radix")]
  # NA: a PUT with pointer controls that writes no line (sas_rt_put_layout())
  out[!is.na(out)]
}

#' Interleave several guarded PUT statements row by row (L1/L2)
#' @export
#' @keywords internal
sas_rt_put_rows <- function(lines, guards, n = NULL) {
  n <- n %||% max(lengths(lines), lengths(guards), 0L)
  if (n == 0) {
    return(character())
  }
  # a line is computed once (literals only) or per row
  if (!all(lengths(lines) %in% c(1L, n)) || !all(lengths(guards) %in% c(1L, n))) {
    rlang::abort(
      "sas_rt_put_rows(): a PUT line or guard does not have one value per row.",
      .internal = TRUE
    )
  }
  lines <- lapply(lines, rep_len, n)
  guards <- lapply(guards, function(g) rep_len(sas_true(g), n))
  txt <- vctrs::vec_interleave(!!!unname(lines), .ptype = character())
  keep <- vctrs::vec_interleave(!!!unname(guards), .ptype = logical())
  out <- as.vector(txt)[as.vector(keep)]
  # NA: a PUT with pointer controls that writes no line (sas_rt_put_layout())
  out[!is.na(out)]
}

#' Stop with a SAS-style error when a data set is not sorted by the BY variables
#' @export
#' @keywords internal
sas_rt_check_sorted <- function(
  df,
  by,
  descending = rep(FALSE, length(by)),
  lens = NULL
) {
  missing_vars <- setdiff(by, names(df))
  if (length(missing_vars) > 0) {
    abort_runtime(paste0("BY variable ", missing_vars[1], " not found"))
  }
  if (nrow(df) > 1) {
    res <- integer(nrow(df) - 1L)
    for (k in seq_along(by)) {
      x <- df[[by[k]]]
      len <- if (!is.null(lens) && length(lens) >= k) lens[[k]] else NA_integer_
      x_check <- if (is.na(len)) {
        x
      } else if (is.character(x)) {
        sas_as_char(x, len)
      } else if (is.double(x) && len < 8L) {
        sas_num_store(x, len)
      } else {
        x
      }
      ck <- sas_cmp(x_check[-nrow(df)], x_check[-1L])
      if (descending[k]) {
        ck <- -ck
      }
      res <- ifelse(res == 0L, ck, res)
    }
    if (any(res > 0L)) abort_runtime(paste("data set is not sorted by", paste(by, collapse = " ")))
  }
  df
}

#' Value of a numeric variable after storage with `len` bytes (3-8)
#' @keywords internal
sas_num_store <- function(x, len) {
  ok <- !is.na(x)
  if (len >= 8L || !any(ok)) {
    return(x)
  }
  b <- matrix(writeBin(as.double(x[ok]), raw(), size = 8L, endian = "big"), nrow = 8L)
  b[(len + 1L):8L, ] <- as.raw(0)
  x[ok] <- readBin(as.vector(b), "double", n = sum(ok), size = 8L, endian = "big")
  x
}

#' Collect PDV rows written by OUTPUT into a tibble
#' @keywords internal
sas_rt_rows_to_tibble <- function(rows, proto) {
  cols <- lapply(names(proto), function(v) {
    vapply(rows, function(r) r[[v]], FUN.VALUE = proto[[v]], USE.NAMES = FALSE)
  })
  names(cols) <- names(proto)
  tibble::as_tibble(cols)
}

#' @export
sas_rt_select_error <- function(line = NULL, col = NULL, .at = NULL) {
  at <- .at %||% c(line, col)
  .fn_sink$event("data.select_unmatched", at = at)
  rt <- rt_diag()
  rt$stop_step <- TRUE
  # A SELECT ERROR stops at the first unmatched observation; what was written
  # before it stays in the output data sets ("may be incomplete").
  rt$allow_partial_stop <- TRUE
  sas_rt_stop_step()
}

# The bound test of an iterative DO for an index `i` past the stop value
# `to`: TRUE (the body runs) when it is past by at most 1.0500003e-8 * |BY|, FALSE
# from 1.0549987e-8 * |BY| on; in between it fails loud.
do_fuzz_lo <- 1.0500003e-8
do_fuzz_hi <- 1.0549987e-8
do_within_fuzz <- function(i, to, by) {
  d <- (i - to) / by
  if (d <= do_fuzz_lo) {
    return(TRUE)
  }
  if (d >= do_fuzz_hi) {
    return(FALSE)
  }
  abort_unsupported(
    "an iterative DO whose index passes the stop value by between 1.0500003e-8 and 1.0549987e-8 times BY"
  )
}

#' DO loop test for an iterative DO
#'
#' The index passes the stop value only when it is past it by more than a
#' small fraction of |BY|: an index that a fractional BY carried just beyond
#' the stop value by rounding (`do f = 0 to 0.3 by 0.1;`: 0.30000000000000004)
#' still runs the body.  The fraction lies between 1.05e-8 and 1.055e-8; an
#' index inside that band fails loud.
#' @export
#' @keywords internal
sas_rt_do_test <- function(i, to, by) {
  if (is.na(by) || by == 0) {
    abort_runtime("invalid DO loop BY value")
  }
  if (is.na(i) || is.na(to)) {
    abort_runtime("invalid DO loop control value")
  }
  if (if (by > 0) i <= to else i >= to) {
    return(TRUE)
  }
  do_within_fuzz(i, to, by)
}

#' The index values of an iterative DO
#'
#' The values of the index variable of a `DO index = from TO to BY by` loop,
#' in order, computed by repeated addition and the end test's fractional-BY
#' fuzz. The attribute `after` is the value of the index after the loop: the
#' last value plus `by`, or `from` when the loop runs zero times. A missing or
#' zero `by` and a missing `from` or `to` stop with the same runtime errors as
#' the row loop.
#' @param from,to,by Numeric scalars: the start, stop and increment.
#' @return A numeric vector (possibly empty) with the attribute `after`.
#' @export
sas_do_seq <- function(from, to, by = 1) {
  if (length(by) != 1L || !is.numeric(by) || is.na(by) || by == 0) {
    abort_runtime("invalid DO loop BY value")
  }
  if (
    length(from) != 1L ||
      !is.numeric(from) ||
      is.na(from) ||
      length(to) != 1L ||
      !is.numeric(to) ||
      is.na(to)
  ) {
    abort_runtime("invalid DO loop control value")
  }
  from <- as.numeric(from)
  to <- as.numeric(to)
  by <- as.numeric(by)
  vals <- numeric(64L)
  n <- 0L
  i <- from
  while (sas_rt_do_test(i, to, by)) {
    if (n == length(vals)) {
      length(vals) <- 2L * length(vals)
    }
    n <- n + 1L
    vals[n] <- i
    i <- i + by
  }
  out <- vals[seq_len(n)]
  attr(out, "after") <- i
  out
}

#' The element of a multi-dimensional array: subscripts `i` of dimensions
#' with lower bounds `lo` and sizes `dims` (row-major)
#' @export
#' @keywords internal
sas_rt_idx_md <- function(i, lo, dims) {
  k <- 0
  for (j in seq_along(dims)) {
    ij <- sas_rt_idx(i[j], lo[j], dims[j]) - 1L
    k <- k * dims[j] + ij
  }
  vctrs::vec_cast(k + 1, integer())
}

#' Validate an array subscript and convert it to a 1-based position
#'
#' A subscript that is not a whole number is truncated toward zero (sasonr
#' arrays do so); a missing one or one outside the bounds is an error.
#' @export
#' @keywords internal
sas_rt_idx <- function(i, lo, dim) {
  k <- trunc(i) - lo + 1
  if (length(k) != 1 || is.na(k) || k < 1 || k > dim) {
    abort_runtime("array subscript out of range")
  }
  # a plain double (the usual subscript): its integer
  if (is.double(k) && is.null(attributes(k))) {
    return(as.integer(k))
  }
  vctrs::vec_cast(k, integer())
}

#' Formatted PUT output (`put x 8.2;`): the field keeps its alignment blanks
#' @export
#' @keywords internal
sas_rt_put_fvalue <- function(value, fmt) sas_fmt_apply(value, fmt)

#' PUT with column/line pointer controls (`@n`, `+n`, `/`)
#'
#' Pieces are written into a line buffer at the current column (overwriting);
#' list and named output leave one blank after the value. `/` starts a new line.
#' `.ls`: the line size (the log's LINESIZE, a FILE's LRECL; `.file`); `.guard`:
#' the rows where the PUT executes (vectorised steps): the result then has one
#' element per row, NA where no line is written.
#' @export
#' @keywords internal
sas_rt_put_layout <- function(
  pieces,
  .ls = rt_linesize(),
  .line = NULL,
  .file = FALSE,
  .guard = NULL
) {
  n <- max(
    1L,
    unlist(lapply(pieces, function(p) {
      if (p$k == "text") {
        length(p$s)
      } else if (!is.null(p$v)) {
        length(p$v)
      } else {
        1L
      }
    })),
    length(.guard)
  )
  if (any(vapply(pieces, function(p) p$k == "text" && length(p$s) == 0, logical(1)))) {
    return(character())
  }
  run <- if (is.null(.guard)) rep(TRUE, n) else rep_len(sas_true(.guard), n)
  has_next <- any(vapply(pieces, function(p) p$k == "next", logical(1)))
  max_text <- sum(vapply(
    pieces,
    function(p) {
      if (p$k != "text" || length(p$s) == 0) {
        return(0L)
      }
      max(nchar(p$s), 0L, na.rm = TRUE)
    },
    0L
  ))
  row <- function(i) {
    lines <- character(length(pieces) + 1L)
    buf <- rep(" ", min(.ls, 32767) + max_text + length(pieces) + 1L)
    nl <- 0L
    buf_len <- 0L
    col <- 1L
    for (j in seq_along(pieces)) {
      p <- pieces[[j]]
      if (p$k == "next") {
        used <- buf[seq_len(buf_len)]
        used[is.na(used)] <- " "
        nl <- nl + 1L
        lines[nl] <- chr_rtrim(paste(used, collapse = ""))
        if (buf_len > 0L) {
          buf[seq_len(buf_len)] <- " "
        }
        buf_len <- 0L
        col <- 1L
        next
      }
      if (p$k %in% c("col", "rel")) {
        v <- rep_len(p$v, n)[i]
        if (is.na(v)) {
          abort_runtime("invalid PUT pointer value")
        }
        nc <- if (p$k == "col") trunc(v) else col + trunc(v)
        if (nc > 32767) {
          # a PUT to the log that starts with a pointer beyond 32767 writes no
          # line; other forms (a FILE, text before it, a `/`) are not implemented yet
          if (!.file && j == 1L && p$k == "col" && !has_next) {
            return(NA_character_)
          }
          abort_unsupported_construct("PUT pointer beyond the line size", .line)
        }
        # what a pointer beyond the line size writes is not implemented yet
        if (nc > .ls) {
          abort_unsupported_construct("PUT pointer beyond the line size", .line)
        }
        col <- max(1L, as.integer(nc))
        next
      }
      t <- rep_len(p$s, n)[i]
      ch <- strsplit(t, "")[[1]]
      if (length(ch) > 0) {
        buf[col:(col + length(ch) - 1L)] <- ch
        buf_len <- max(buf_len, col + length(ch) - 1L)
      }
      col <- col + length(ch)
      if (isTRUE(p$blank)) {
        buf_len <- max(buf_len, col)
        col <- col + 1L
      }
    }
    used <- buf[seq_len(buf_len)]
    used[is.na(used)] <- " "
    nl <- nl + 1L
    lines[nl] <- chr_rtrim(paste(used, collapse = ""))
    # a pointer line longer than the line size is not implemented yet (sas_rt_put_line() wraps list output)
    if (any(nchar(lines[seq_len(nl)]) > .ls)) {
      abort_unsupported_construct("PUT with pointer controls writing past the line size", .line)
    }
    paste(lines[seq_len(nl)], collapse = "\n")
  }
  out <- rep(NA_character_, n)
  for (i in which(run)) {
    out[i] <- row(i)
  }
  if (is.null(.guard)) out[!is.na(out)] else out
}

# The operations of a fold, with the groups (`list(...)` calls) of a long
# chain spliced in.
fold_steps <- function(steps) {
  grp <- vapply(steps, function(s) is.call(s) && identical(s[[1L]], quote(list)), NA)
  if (!any(grp)) {
    return(steps)
  }
  unlist(
    lapply(seq_along(steps), function(k) if (grp[k]) as.list(steps[[k]])[-1L] else steps[k]),
    recursive = FALSE
  )
}

#' Long chains of operations (translated code)
#'
#' Translated code writes a chain of many operations of one family (`a + b +
#' c + ...`, or the nesting `a + (b + (c + ...))`) as one fold instead of
#' nested calls.  `sas_rt_lfold(.init, ...)` evaluates `.init`, then each
#' operation in `...` in turn with `.sas_acc` bound to the result so far.
#' `sas_rt_rfold(.ops, ...)` takes the evaluated operands of a right-nested
#' chain (the left operands from the outside in, then the innermost
#' operation) and applies the operations in `...` from the inside out, each
#' with `.sas_lhs` (its left operand) and `.sas_acc` (the result inside it).
#' The operations are evaluated in the frame of the call.
#' @param .init The innermost operand of a left-nested chain.
#' @param .ops The operands of a right-nested chain.
#' @param ... The operations, unevaluated (a long chain gives them in groups,
#'   `list()` calls of up to 128 operations).
#' @return The value of the chain.
#' @keywords internal
#' @export
sas_rt_lfold <- function(.init, ...) {
  steps <- fold_steps(eval(substitute(alist(...))))
  env <- new.env(parent = parent.frame())
  acc <- .init
  for (s in steps) {
    assign(".sas_acc", acc, envir = env)
    acc <- eval(s, env)
  }
  acc
}

#' @rdname sas_rt_lfold
#' @export
sas_rt_rfold <- function(.ops, ...) {
  steps <- fold_steps(eval(substitute(alist(...))))
  env <- new.env(parent = parent.frame())
  acc <- .ops[[length(.ops)]]
  for (k in rev(seq_along(steps))) {
    assign(".sas_lhs", .ops[[k]], envir = env)
    assign(".sas_acc", acc, envir = env)
    acc <- eval(steps[[k]], env)
  }
  acc
}
