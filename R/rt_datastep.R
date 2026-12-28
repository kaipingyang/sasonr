# DATA step runtime helpers (core).
#
# These helpers implement DATA step statements and generated-code runtime for
# features that are not SAS value semantics.  They moved out of the
# function-layer files (spec 23 row 3).

#' Text written by PUT for one value (list or named output)
#' @export
#' @keywords internal
sas_rt_put_value <- function(value, fmt = NULL) {
  # list and named output write character values without leading blanks
  if (is.character(value)) {
    out <- strip_both(sas_format(value, fmt))
    # a blank character value is written as one blank (a direct PUT of a
    # blank character variable writes a blank, then the item's blank)
    out[!nzchar(out)] <- " "
    return(out)
  }
  trimws(sas_format(value, fmt))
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
sas_rt_check_sorted <- function(df, by, descending = rep(FALSE, length(by))) {
  missing_vars <- setdiff(by, names(df))
  if (length(missing_vars) > 0) {
    abort_runtime(paste0("BY variable ", missing_vars[1], " not found"))
  }
  if (nrow(df) > 1) {
    res <- integer(nrow(df) - 1L)
    for (k in seq_along(by)) {
      x <- df[[by[k]]]
      ck <- sas_cmp(x[-nrow(df)], x[-1L])
      if (descending[k]) {
        ck <- -ck
      }
      res <- ifelse(res == 0L, ck, res)
    }
    if (any(res > 0L)) abort_runtime(paste("data set is not sorted by", paste(by, collapse = " ")))
  }
  df
}

#' Collect PDV rows written by OUTPUT into a tibble
#' @export
#' @keywords internal
sas_rt_rows_to_tibble <- function(rows, proto) {
  cols <- lapply(names(proto), function(v) {
    vapply(rows, function(r) r[[v]], FUN.VALUE = proto[[v]], USE.NAMES = FALSE)
  })
  names(cols) <- names(proto)
  tibble::as_tibble(cols)
}

#' @export
sas_rt_select_error <- function(line) {
  abort_runtime("no WHEN clause matched and there is no OTHERWISE", line)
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

#' Running total for a vectorised sum statement (`n + x;`)
#'
#' The accumulator after each row: the additions in row order in double
#' precision (as SUM(acc, x): a missing value counts as +0, both missing stay
#' missing); never cumsum(), which accumulates in extended precision.  With
#' `first` (the FIRST. flag of a reset `if first.g then n = init;`) the total
#' starts again at `init` on every row where the flag is set.  The additions
#' are those of [collapse::fcumsum()] over [sas_rt_sum_incr()].  An addition
#' that overflows (a data error in a SAS program) fails loud.
#' @export
#' @keywords internal
sas_rt_cumsum <- function(x, init, n, first = NULL) {
  inc <- sas_rt_sum_incr(x, init, first, n)
  g <- if (!is.null(first)) sas_rt_runs(first)
  sas_rt_sum_total(collapse::fcumsum(inc, g = g, na.rm = TRUE))
}

#' Increments of a sum statement for collapse::fcumsum()
#'
#' `collapse::fcumsum(sas_rt_sum_incr(x, start, first), g = sas_rt_runs(first))`
#' is the running total of the sum statement `v + x;` whose accumulator is
#' `start` on the first row and on every row where `first` is set: the
#' (grouped) cumulative sum adds the increments in row order in double
#' precision, one addition per row, as the sum statement does.  A missing `x`
#' adds 0; the first row of each run carries `start + x` (the first addition
#' of the sum statement).  A missing `start` (`.`, reset with `v = .`) stays
#' missing while the values of the run are missing: those rows keep their
#' missing value (fcumsum with `na.rm = TRUE` leaves them and skips them), the
#' first value that is not missing starts the total at `0 + x`.  `start` must
#' not be -0 (fcumsum begins at +0).
#' @param x The values added (numeric, as long as the data).
#' @param start The accumulator before the first addition of a run.
#' @param first NULL or the FIRST. flag that starts a new run.
#' @param n The number of rows (`x` is recycled to it).
#' @param run NULL (the statement runs on every row) or a logical vector: the
#'   rows where it runs (inside IF/SELECT); the other rows add nothing.
#' @param init The accumulator before the first row when `first` is not set
#'   there (a reset under conditions, `if c then v = 0;`): the RETAIN value
#'   (not missing, not -0).
#' @export
#' @keywords internal
sas_rt_sum_incr <- function(
  x,
  start,
  first = NULL,
  n = length(first %||% x),
  run = NULL,
  init = start
) {
  x <- rep_len(as.numeric(x), n)
  start <- as.numeric(start)
  if (n == 0L) {
    return(x)
  }
  if (has_subnormal(x) || has_subnormal(start)) {
    abort_subnormal("a sum statement")
  }
  # rows where the sum statement does not run (`run` not TRUE) add nothing
  skip <- if (is.null(run)) rep(FALSE, n) else !(rep_len(as.logical(run), n) %in% TRUE)
  if (is.na(start)) {
    # per run: the leading missing values keep the missing total (their kind
    # must be the total's), the first value that is not missing starts it;
    # a row where the statement does not run keeps the total as it is
    miss <- is.na(x) | skip
    g <- if (!is.null(first)) sas_rt_runs(first)
    seen <- collapse::fcumsum(as.integer(!miss), g = g) > 0L
    lead <- which(!seen & !skip)
    if (length(lead) && any(sas_miss_code(x[lead]) != sas_miss_code(start))) {
      abort_unsupported("a sum statement adding a missing value of another kind to a missing total")
    }
    x[!seen & skip] <- start
    prev <- c(FALSE, seen[-n])
    if (!is.null(first)) {
      prev[as.logical(first)] <- FALSE
    }
    x[seen & miss] <- 0
    on <- which(seen & !prev)
    x[on] <- 0 + x[on]
    return(x)
  }
  if (start == 0 && 1 / start < 0) {
    abort_unsupported("a sum statement whose total starts at -0")
  }
  x[is.na(x) | skip] <- 0
  if (is.null(first)) {
    x[1L] <- start + x[1L]
    return(x)
  }
  first <- rep_len(as.logical(first), n)
  init <- as.numeric(init)
  if (!first[1L]) {
    if (is.na(init) || (init == 0 && 1 / init < 0)) {
      abort_unsupported("a sum statement whose total starts at a missing value or -0")
    }
    x[1L] <- init + x[1L]
  }
  starts <- which(first)
  x[starts] <- start + x[starts]
  x
}

#' A temporary array of constants as a look-up
#'
#' The values of the elements at subscripts `i` of a one-dimensional
#' _TEMPORARY_ array with initial values `vals` and lower bound `lo` that the
#' step never assigns. A subscript that is not a whole number is truncated
#' toward zero (as everywhere in sasonr arrays). A subscript outside the bounds
#' after truncation (also a missing one) is unsupported here: the engine
#' re-runs the step row by row, which raises the out-of-range error where it
#' occurs.
#' @param i The subscripts (numeric).
#' @param vals The initial values of the elements.
#' @param lo The lower bound of the array.
#' @export
#' @keywords internal
sas_rt_tarr <- function(i, vals, lo) {
  k <- trunc(as.numeric(i)) - lo + 1
  ok <- !is.na(k) & k >= 1 & k <= length(vals)
  if (!all(ok)) {
    abort_unsupported("an array subscript out of range in vectorised code")
  }
  vals[k]
}

#' Run numbers of a FIRST. flag (the groups of collapse::fcumsum())
#'
#' 1 on the first row, one more on every row where `first` is set, as a
#' collapse `qG` grouping vector.
#' @param first A FIRST. flag (numeric 0/1 or logical).
#' @export
#' @keywords internal
sas_rt_runs <- function(first) {
  f <- as.logical(first)
  if (length(f)) {
    f[1L] <- TRUE
  }
  id <- cumsum(f)
  structure(id, N.groups = if (length(id)) id[length(id)] else 0L, class = c("qG", "na.included"))
}

#' The running total of a vectorised sum statement, checked
#'
#' An addition that overflows (a data error in a SAS program: its NOTE,
#' `_ERROR_`, a missing result) is not supported and fails loud.
#' @param x The result of collapse::fcumsum() over [sas_rt_sum_incr()].
#' @export
#' @keywords internal
sas_rt_sum_total <- function(x) {
  if (any(is.infinite(x))) {
    abort_unsupported("a sum statement whose addition overflows")
  }
  # a running total below the smallest normal number: not known
  if (has_subnormal(x)) {
    abort_subnormal("a sum statement")
  }
  x
}

#' A retained running value over the rows: `t = t + e;`
#'
#' Row by row `t[r] = t[r - 1] + e[r]` with the + operator of the step
#' (missing when an operand is missing, its place counted for the NOTE),
#' starting from `start` on the first row, or on every row of the FIRST. flag
#' `first` (the reset `if first.g then t = c;`). The additions run in row order
#' in double precision (collapse::fcumsum()); the result is checked against
#' the operator applied to the previous values, and anything else (a total
#' that overflows, a difference in the last bit) is not supported here (the
#' step then runs row by row).
#' @param e The values added (numeric, one per row).
#' @param start The value before the first row (of each run of `first`).
#' @param first NULL or the FIRST. flag of the reset.
#' @param n The number of rows (`e` is recycled to it).
#' @param side `"lhs"` for `t + e`, `"rhs"` for `e + t`.
#' @param .at,.exact,.gen_a,.gen_b As for the + operator ([sas_add()]).
#' @export
#' @keywords internal
sas_rt_recur_add <- function(
  e,
  start,
  first = NULL,
  n = length(first %||% e),
  side = "lhs",
  .at = NULL,
  .exact = TRUE,
  .gen_a = FALSE,
  .gen_b = FALSE
) {
  if (!is.double(e) && !is.logical(e) && !is.integer(e) || is.object(e)) {
    abort_unsupported("a running value of a value that is not a plain number")
  }
  e <- rep_len(as.numeric(e), n)
  start <- as.numeric(start)
  if (n == 0L) {
    return(e)
  }
  if (is.null(first)) {
    starts <- 1L
    g <- NULL
  } else {
    f <- as.logical(first)
    if (!isTRUE(f[1L])) {
      abort_unsupported("a running value whose first row is not a FIRST. row")
    }
    starts <- which(f)
    g <- sas_rt_runs(first)
  }
  x <- e
  x[starts] <- start + e[starts]
  miss <- is.na(x)
  any_miss <- any(miss)
  if (any_miss) {
    # missing from the first missing value of a run on
    after <- collapse::fcumsum(as.integer(miss), g = g) > 0L
    x[miss] <- 0
  }
  tot <- collapse::fcumsum(x, g = g)
  attributes(tot) <- NULL
  if (any_miss) {
    tot[after] <- NA_real_
  }
  if (any(is.infinite(tot))) {
    abort_unsupported("a running value whose addition overflows")
  }
  prev <- c(start, tot[-n])
  prev[starts] <- start
  raw <- if (side == "lhs") prev + e else e + prev
  raw[is.na(raw)] <- NA_real_
  if (!identical(raw, tot, num.eq = FALSE)) {
    abort_unsupported("a running value that differs from the addition row by row")
  }
  if (side == "lhs") {
    op_arith(prev, e, "+", .at = .at, .exact = .exact, .gen_a = .gen_a, .gen_b = .gen_b)
  } else {
    op_arith(e, prev, "+", .at = .at, .exact = .exact, .gen_a = .gen_a, .gen_b = .gen_b)
  }
}

#' The rows written by the OUTPUT statements of a vectorised step
#'
#' `sas_rt_snap_new(vars)` holds them; `df |> sas_rt_snap(snap, guard, to)`
#' (one per OUTPUT statement, where it stands in the pipeline) keeps the
#' output columns `vars` and the row number `.r` of the rows where the guard
#' column is TRUE (all rows without one) and returns `df` unchanged;
#' `sas_rt_snap_rows(snap, k)` gives the rows written to the `k`-th output
#' data set in the order the step writes them: by row, and within a row in
#' statement order.
#' @param vars The output columns (of all output data sets).
#' @export
#' @keywords internal
sas_rt_snap_new <- function(vars = character()) {
  snap <- new.env(parent = emptyenv())
  snap$vars <- c(vars, ".r")
  snap$parts <- list()
  snap$to <- list()
  snap
}

#' @rdname sas_rt_snap_new
#' @param df The data of the step at the OUTPUT statement.
#' @param snap The result of `sas_rt_snap_new()`.
#' @param guard NULL or the name of the logical guard column.
#' @param to NULL (an OUTPUT statement without data set names: every output
#'   data set) or the positions of the output data sets it names.
#' @export
sas_rt_snap <- function(df, snap, guard = NULL, to = NULL) {
  rows <- df[snap$vars]
  if (!is.null(guard)) {
    rows <- vctrs::vec_slice(rows, which(df[[guard]] %in% TRUE))
  }
  env_append(snap, "parts", rows)
  env_append(snap, "to", to)
  df
}

#' @rdname sas_rt_snap_new
#' @param k The position of the output data set on the DATA statement.
#' @export
sas_rt_snap_rows <- function(snap, k = 1L) {
  parts <- snap$parts
  if (length(snap$to)) {
    parts <- parts[vapply(snap$to, function(t) is.null(t) || k %in% t, NA)]
  }
  if (!length(parts)) {
    parts <- list(vctrs::vec_slice(snap$parts[[1]], 0L))
  }
  out <- vctrs::vec_rbind(!!!parts)
  out <- vctrs::vec_slice(out, order(out$.r, method = "radix"))
  out$.r <- NULL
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
sas_rt_put_fvalue <- function(value, fmt) sas_format(value, fmt)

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

#' Running total of a sum statement
#'
#' `sas_cumsum(x)` is the value of the accumulator of the SAS sum statement
#' `total + x;` after each row:
#'
#' * The accumulator starts at `init` (0, its documented initial value,
#'   unless a RETAIN statement gives another one) and keeps its value from
#'   row to row.
#' * A missing value of `x` adds 0, so the total is never missing.
#' * The additions are made one row after the other in double precision, as
#'   the sum statement makes them ([collapse::fcumsum()]); R's `cumsum()` adds in extended
#'   precision and can differ in the last bits.
#' * A total too large for a number (overflow) fails.
#'
#' For a total per BY group, as `if first.grp then total = 0;` before the
#' sum statement, call it inside `dplyr::mutate(.by = grp)`.
#'
#' @param x A numeric vector: the values added, in row order.
#' @param init The value of the accumulator before the first row (a number,
#'   not missing).
#' @return A numeric vector as long as `x`.
#' @family SAS operators and values
#' @examples
#' # a missing value adds 0
#' sas_cumsum(c(1, NA, 2))
#' # 1 1 3
#' # RETAIN total 10;
#' sas_cumsum(c(1, 2), init = 10)
#' # 11 13
#' # one addition per row in double precision
#' sas_cumsum(c(1e16, 1, -1e16))
#' # 1e16 1e16 0
#' @export
sas_cumsum <- function(x, init = 0) {
  if (!is.numeric(x) && !(is.logical(x) && all(is.na(x)))) {
    rlang::abort("`x` of `sas_cumsum()` must be numeric.", class = "sasonr_error")
  }
  if (!is.numeric(init) || length(init) != 1L || is.na(init)) {
    rlang::abort(
      "`init` of `sas_cumsum()` must be one number that is not missing.",
      class = "sasonr_error"
    )
  }
  # the running total of the sum statement of translated code
  sas_rt_cumsum(as.numeric(x), init, length(x))
}
