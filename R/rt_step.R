# DATA step run-time helpers that translated code and the engine call: external
# files, data set reads, SET and MERGE input, control flow signals, the sum
# statement and PROC FORMAT registration.  They use the session and the step's
# diagnostic state, so they belong to the engine, not to the function layer
# (spec 04 section 4.7; moved out of runtime.R and formats.R unchanged).

#' Write the PUT output of a step to an external file (FILE statement)
#'
#' Paths are relative to the working directory; `mod = TRUE` appends.
#' @export
#' @keywords internal
sas_rt_file_write <- function(path, lines, mod = FALSE) {
  # every PUT line is a record, an empty one too (log_split_lines())
  lines <- log_split_lines(lines %||% character(), put = rep(TRUE, length(lines)))$lines
  # a file in a directory that does not exist cannot be opened (an ERROR)
  if (!dir.exists(dirname(path))) {
    abort_runtime(paste0("Physical file does not exist, ", path))
  }
  # while the engine runs a step the write waits for the run the engine
  # keeps (step_commit.R)
  rt <- .active$rt
  if (!is.null(rt) && is.list(rt$file_pending)) {
    rt$file_pending[[length(rt$file_pending) + 1L]] <- list(path = path, lines = lines, mod = mod)
    return(invisible())
  }
  rt_file_write_now(path, lines, mod)
}

# Write the records `lines` to the file `path` (`mod`: append).
rt_file_write_now <- function(path, lines, mod) {
  con <- file(path, open = if (mod) "ab" else "wb")
  on.exit(close(con))
  if (length(lines)) {
    writeLines(lines, con, useBytes = TRUE)
  }
  invisible()
}

#' A member of a permanent library (LIBNAME) as a data frame
#'
#' The member was loaded into the session's store when the step was analysed
#' (library.R).
#' @export
#' @keywords internal
sas_rt_lib_member <- function(name) {
  d <- get0(name, envir = .active$session$work, inherits = FALSE)
  if (is.null(d)) {
    abort_runtime(paste0("data set ", toupper(name), " is not read"))
  }
  d
}

# The variables of a library member the session holds when it read only some
# of them (library.R, lib_step_need()); NULL for a full member.
rt_partial_cols <- function(session, key) {
  st <- session$lib_files[[key]]
  if (is.null(st$cols)) {
    return(NULL)
  }
  cur <- get0(key, envir = session$work, inherits = FALSE)
  if (bits_identical(cur, st$data)) st$cols
}

#' Fetch a WORK data set and apply KEEP=/DROP=/RENAME=/FIRSTOBS=/OBS=
#'
#' `work` is the WORK library (a list) or the data set itself (a data frame,
#' as in the tidy form of a script; `name` is then not used).
#' @export
#' @keywords internal
sas_rt_ds <- function(
  work,
  name,
  keep = NULL,
  drop = NULL,
  rename = NULL,
  firstobs = NULL,
  obs = NULL
) {
  d <- if (is.data.frame(work)) work else work[[name]]
  # a member of a permanent library (library.R)
  if (is.null(d) && grepl(".", name, fixed = TRUE)) {
    d <- sas_rt_lib_member(name)
  }
  if (is.null(d)) {
    abort_runtime(paste0("data set WORK.", toupper(name), " does not exist"))
  }
  # a library member the session read only some variables of
  # (lib_step_need()): the reader must name only those
  if (!is.data.frame(work) && grepl(".", name, fixed = TRUE) && !is.null(.active$session)) {
    cols <- rt_partial_cols(.active$session, name)
    if (!is.null(cols) && (is.null(keep) || !all(keep %in% cols))) {
      abort_unsupported(paste0(
        "reading variables of ",
        toupper(name),
        " that the step was not given"
      ))
    }
  }
  if (!is.null(keep)) {
    d <- d[intersect(keep, names(d))]
  }
  if (!is.null(drop)) {
    d <- d[setdiff(names(d), drop)]
  }
  if (!is.null(rename)) {
    names(d)[match(names(rename), names(d))] <- unname(rename)
  }
  if (!is.null(firstobs) || !is.null(obs)) {
    from <- firstobs %||% 1
    to <- min(obs %||% nrow(d), nrow(d))
    d <- d[seq_len(max(0, to - from + 1)) + from - 1, , drop = FALSE]
  }
  # the BY order of the SET a program-path step reads: the step runner binds
  # the BY spec, so the generated body has no sas_rt_check_sorted() call; a
  # step with several readers checks each data set it reads
  by <- ds_ctx_state$by
  if (!is.null(by) && length(by$vars) && !isTRUE(by$notsorted)) {
    reads <- by$reads
    if (is.null(reads) || tolower(name) %in% reads) {
      d <- sas_rt_check_sorted(
        d,
        by$vars,
        by$descending %||% rep(FALSE, length(by$vars)),
        by$lens
      )
    }
  }
  # the read of the data set (its NOTE; notes.R, rt_read_open())
  rt_read_open(tibble::as_tibble(d), name)
}

#' Truncate character columns to PDV lengths (later data sets of SET/MERGE)
#' @export
#' @keywords internal
sas_rt_trunc_chars <- function(df, lens) {
  for (v in names(lens)) {
    if (v %in% names(df)) df[[v]] <- sas_as_char(df[[v]], lens[[v]])
  }
  # the last stage of a read (notes.R, rt_read_open())
  rt_read_stage(rt_diag(), df, "trunc")
}

# A step whose inputs hold one variable as numeric in one data set
# and as character in another ("Variable x has been defined as both character
# and numeric", a compile-time ERROR).  Found here, at run time, it fails loud
# instead of letting vctrs raise its own error.
check_input_types <- function(dfs) {
  seen <- list()
  for (df in dfs) {
    for (v in names(df)) {
      if (v == ".src") {
        next
      }
      is_chr <- is.character(df[[v]])
      if (is.null(seen[[v]])) {
        seen[[v]] <- is_chr
      } else if (!identical(seen[[v]], is_chr)) {
        abort_unsupported_construct(
          paste0("Variable ", v, " has been defined as both character and numeric.")
        )
      }
    }
  }
  invisible()
}

#' Combine the data sets of a SET statement (concatenate, or interleave with BY)
#' @export
#' @keywords internal
sas_rt_set_input <- function(dfs, in_vars = NULL, by = NULL, descending = NULL) {
  check_input_types(dfs)
  for (j in seq_along(dfs)) {
    dfs[[j]][[".src"]] <- rep(j, nrow(dfs[[j]]))
  }
  d <- dplyr::bind_rows(dfs)
  if (!is.null(in_vars)) {
    for (j in seq_along(in_vars)) {
      if (!is.na(in_vars[j])) d[[in_vars[j]]] <- as.numeric(d$.src == j)
    }
  }
  if (!is.null(by) && length(dfs) > 1) {
    for (df in dfs) {
      sas_rt_check_sorted(df, by, descending %||% rep(FALSE, length(by)))
    }
    d <- d[sas_order(d, c(by, ".src"), c(descending %||% rep(FALSE, length(by)), FALSE)), ]
  }
  d$.src <- NULL
  pad_char_columns(d)
}

pad_char_columns <- function(df) {
  if (!nrow(df)) {
    return(df)
  }
  for (j in which(vapply(df, is.character, NA, USE.NAMES = FALSE))) {
    df[[j]] <- pad_char_column(df[[j]])
  }
  df
}

# One character column padded to its longest value (at least 1 byte):
# sas_as_char(x, descriptor_default(x)) with the distinct values found once (a
# column already at one length, as a column of a stored data set is, comes
# back as it is).
pad_char_column <- function(x) {
  b <- chr_blank_na(x)
  d <- chr_distinct(b)
  if (is.null(d)) {
    return(sas_as_char(x, descriptor_default(x)))
  }
  n <- nchar(d$u)
  len <- max(1L, n)
  if (all(n == len)) {
    return(b)
  }
  chr_distinct_map(d, char_pad_ascii(d$u, len))
}

#' Build the observation plan of a match-merge (MERGE + BY)
#'
#' A BY group in which more than one data set has several rows queues the
#' log NOTE about repeats of BY values.  Repeats in several data sets that
#' never share a BY group write no NOTE.
#' @export
#' @keywords internal
sas_rt_merge_plan <- function(dfs, by, descending = rep(FALSE, length(by)), in_vars = NULL) {
  for (df in dfs) {
    sas_rt_check_sorted(df, by, descending)
  }
  keys <- dplyr::bind_rows(lapply(seq_along(dfs), function(j) {
    k <- dfs[[j]][by]
    k$.src <- rep(j, nrow(k))
    k$.row <- seq_len(nrow(k))
    k
  }))
  keys <- keys[sas_order(keys, c(by, ".src", ".row"), c(descending, FALSE, FALSE)), ]
  grp <- cumsum(rlang::exec(key_change, !!!unname(as.list(keys[by]))))
  plan <- merge_plan_rows(keys, grp, length(dfs), by)
  if (isTRUE(attr(plan, "repeats"))) {
    rt <- rt_diag()
    rt$merge_repeats <- TRUE
  }
  attr(plan, "repeats") <- NULL
  # FIRST. and LAST. of the k-th BY variable from those of the one before (a
  # change of any of the first k keys): a call per prefix of the keys took
  # time n^2 in the BY variables; all columns added at once
  flags <- list()
  chg <- NULL
  for (k in seq_along(by)) {
    ck <- by_keys_change(plan[[by[k]]])
    chg <- if (is.null(chg)) ck else chg | ck
    flags[[paste0("first.", by[k])]] <- as.numeric(chg)
    flags[[paste0("last.", by[k])]] <- as.numeric(c(chg[-1L], length(chg) > 0))[seq_along(chg)]
  }
  if (length(flags)) {
    plan[names(flags)] <- flags
  }
  plan
}

# The rows of a match-merge plan, computed for all BY groups at once.
#
# `keys`: the BY values of all data sets in BY order, with `.src` (the data
# set) and `.row` (its row); `grp`: the BY group of each key row; `n_src`: the
# number of data sets.  Within a BY group the n-th plan row takes the n-th row
# of each data set that has one (in the order the rows appear in `keys`), and
# there are as many plan rows as the data set with the most rows has.  The
# BY values of a plan row are those of the group's first key row.  Attribute
# "repeats": a BY group in which more than one data set has several rows.
merge_plan_rows <- function(keys, grp, n_src, by) {
  nk <- length(grp)
  # no observations in any data set: a plan without rows
  n_grp <- if (nk) grp[nk] else 0L
  id <- (as.integer(grp) - 1L) * n_src + as.integer(keys$.src)
  # rows of one data set within one group, in their order of appearance
  o <- order(id, method = "radix")
  ido <- id[o]
  pos <- integer(nk)
  pos[o] <- seq_len(nk) - match(ido, ido) + 1L
  cnt <- matrix(
    tabulate(id, n_grp * n_src),
    nrow = n_grp,
    ncol = n_src,
    byrow = TRUE
  )
  m <- cnt[, 1L]
  for (j in seq_len(n_src)[-1L]) {
    m <- pmax(m, cnt[, j])
  }
  n_plan <- sum(m)
  pstart <- c(0L, cumsum(m))[seq_len(n_grp)]
  prow <- pstart[grp] + pos
  pgrp <- rep.int(seq_len(n_grp), m)
  plan <- list(.new = sequence(m) == 1L)
  for (j in seq_len(n_src)) {
    r <- rep(NA_integer_, n_plan)
    hit <- keys$.src == j
    r[prow[hit]] <- as.integer(keys$.row[hit])
    plan[[paste0(".r", j)]] <- r
  }
  for (j in seq_len(n_src)) {
    plan[[paste0(".in", j)]] <- as.numeric(cnt[pgrp, j] > 0L)
  }
  gfirst <- which(!duplicated(grp))[pgrp]
  for (v in by) {
    plan[[v]] <- keys[[v]][gfirst]
  }
  plan <- tibble::as_tibble(plan)
  attr(plan, "repeats") <- any(rowSums(cnt > 1L) > 1L)
  plan
}

#' The input table of a match-merge (MERGE + BY): one row per row of the plan
#'
#' One row per row of [sas_rt_merge_plan()], with the values the program data
#' vector holds after the MERGE read of that row: at the first row of a BY
#' group every variable starts missing; each data set that has a row writes
#' its variables in MERGE order (a later data set wins); a data set that has
#' run out of rows in the group writes nothing, so its variables keep their
#' value from the previous row of the group.  IN= variables and FIRST./LAST.
#' flags come from the plan.  Only valid when the step does not change a
#' variable read by MERGE on a row where it keeps the value of the previous
#' row (the row-wise path carries the changed value): `assigned`, the
#' variables read by MERGE that the step assigns, must have no such row (no
#' data set that holds the variable writes it and the row starts no BY
#' group); else the step is re-run row by row.  `.line`: the line of the
#' MERGE statement.
#' @export
#' @keywords internal
sas_rt_merge_input <- function(
  dfs,
  by,
  descending = rep(FALSE, length(by)),
  in_vars = NULL,
  assigned = character(),
  .line = NULL
) {
  check_input_types(dfs)
  plan <- sas_rt_merge_plan(dfs, by, descending)
  vars <- unique(vctrs::list_unchop(
    lapply(dfs, names),
    ptype = character(),
    name_spec = rlang::zap()
  ))
  n <- nrow(plan)
  pos <- seq_len(n)
  # the plan row that starts the BY group of each row
  gstart <- if (n) cummax(ifelse(plan$.new, pos, 0L)) else integer()
  # which data sets hold each variable (a vars x data sets matrix)
  has <- matrix(
    vapply(dfs, function(df) vars %in% names(df), logical(length(vars))),
    nrow = length(vars)
  )
  # the rows each variable takes depend only on which data sets hold it:
  # computed once per such combination, not once per variable
  idx_of <- list()
  carry_of <- list()
  out <- vector("list", length(vars))
  names(out) <- vars
  for (i in seq_along(vars)) {
    v <- vars[[i]]
    js <- which(has[i, ])
    key <- paste(js, collapse = ",")
    idx <- idx_of[[key]]
    if (is.null(idx)) {
      sizes <- vapply(dfs[js], function(df) length(df[[v]]), 1L)
      offs <- cumsum(c(0L, sizes))[seq_along(js)]
      # the row (in the values of the data sets in turn) a data set writes on
      # each plan row; later data sets win
      src <- rep(NA_integer_, n)
      for (k in seq_along(js)) {
        r <- plan[[paste0(".r", js[k])]]
        hit <- !is.na(r)
        src[hit] <- offs[k] + r[hit]
      }
      carry_of[[key]] <- any(is.na(src) & !plan$.new)
      # the last row of the group so far on which some data set wrote `v`
      w <- if (n) cummax(ifelse(is.na(src), 0L, pos)) else integer()
      idx <- rep(NA_integer_, n)
      take <- w > 0L & w >= gstart
      idx[take] <- src[w[take]]
      idx_of[[key]] <- idx
    }
    if (v %in% assigned && isTRUE(carry_of[[key]])) {
      abort_unsupported(
        paste0(
          "a variable read by MERGE (",
          toupper(v),
          ") that the step assigns, on a row where its data sets have no observation"
        ),
        .line
      )
    }
    cols <- lapply(dfs[js], `[[`, v)
    bare <- lapply(cols, function(x) {
      attributes(x) <- NULL
      x
    })
    vals <- if (length(bare) == 1L) bare[[1L]] else vctrs::vec_c(!!!bare)
    col <- vals[idx]
    a <- attributes(cols[[1]])
    if (length(a)) {
      attributes(col) <- a[setdiff(names(a), "names")]
    }
    out[[i]] <- col
  }
  if (!length(vars)) {
    out <- list()
  }
  d <- tibble::as_tibble(out, .rows = n)
  for (j in seq_along(in_vars)) {
    if (!is.na(in_vars[j])) d[[in_vars[j]]] <- if (n) plan[[paste0(".in", j)]] else numeric()
  }
  for (v in by) {
    for (f in paste0(c("first.", "last."), v)) {
      d[[f]] <- if (n) plan[[f]] else numeric()
    }
  }
  pad_char_columns(d)
}

# An iteration of a step with a reading statement ended (normally or by
# DELETE) without executing one.  After its observation, if any, is written
# the step stops with the looping NOTE.  `why`: the step has a shape whose
# behaviour here is not known (it fails loud).
#' @export
sas_rt_loop_unread <- function(why = NULL) {
  if (!is.null(why)) {
    abort_unsupported(why)
  }
  rt <- rt_diag()
  rt$looping <- TRUE
  invisible()
}

#' @export
sas_rt_stop_step <- function(stmt = FALSE) {
  # `stmt`: a STOP statement of the program (not the end of the input)
  if (stmt) {
    rt <- rt_diag()
    rt$stop_stmt <- TRUE
  }
  rlang::signal(message = "stop", class = "sasonr_stop")
  abort_runtime("STOP signalled outside a DATA step loop")
}

#' The sum statement of row-wise code: SUM(total, value), checked
#'
#' A total that falls below the smallest normal number is not known for the
#' sum statement and fails loud.
#' @param total,x The running total and the value added.
#' @export
#' @keywords internal
sas_rt_sum_stmt <- function(total, x) {
  # two numbers, neither missing, both and their sum finite and 0 or normal,
  # inside a step once the registry gate of SUM has passed: the sum, which is
  # what the checked call of SUM below gives for them
  if (
    is.double(total) &&
      is.double(x) &&
      length(total) == 1L &&
      length(x) == 1L &&
      !is.object(total) &&
      !is.object(x) &&
      !is.na(total) &&
      !is.na(x)
  ) {
    s <- total + x
    if (
      is.finite(s) &&
        (s == 0 || abs(s) >= sas_double_min) &&
        (total == 0 || abs(total) >= sas_double_min) &&
        (x == 0 || abs(x) >= sas_double_min) &&
        is.null(.fn_state$fn_layer) &&
        !is.null(.active$session) &&
        !is.null(fn_layer_ok$sub[["sum"]])
    ) {
      return(as.numeric(s))
    }
  }
  if (is.double(total) && is.double(x) && has_subnormal(total + x)) {
    abort_subnormal("a sum statement")
  }
  sas_fn_sum(total, x)
}

#' Register a user-defined format or informat in the run-time catalogue
#' @param def list(kind = "value"/"invalue", name, char, entries, default_w,
#'   upcase, just); each entry: list(other, lo, hi, lo_excl, hi_excl, label,
#'   nested (format spec or NULL)).
#' @export
#' @keywords internal
sas_rt_define_format <- function(def) {
  key <- paste0(def$kind, ":", if (def$char) "$", def$name)
  s <- sas_rt_active()
  if (is.null(s)) {
    rlang::abort(
      "sas_rt_define_format() registers a format in a session: call it inside sas_run().",
      class = "sasonr_error"
    )
  }
  s$formats[[key]] <- def
  invisible(NULL)
}
