# The procedure form of the DATA step (spec 12 section 9, form B2; the
# decisions of section 15); the translator writes it for the steps that
# codegen_form.R takes (`translated`: the function is that translation).
#
#   s |> sas_data_step(
#     data = "want",
#     set = "have", by = grp,
#     \(df) df |> ... |> sas_data_output("want"),
#     .sas_src = sas_src(16:27, "data want; ...")
#   )
#
# The arguments declare the inputs (`set` or `merge`, `by`, `end`, `dow`) and
# the outputs (`data`); the function computes the step on one data frame.
# The shell (ds_form_exec()) runs inside the program path: it reads the
# declared inputs (read NOTEs, FIRST./LAST., IN=, END=), calls the function
# under a step recorder (the OUTPUT and CALL SYMPUT stages append to it; it is
# collected once the function returns), derives and checks the attributes of
# the outputs, puts their columns in PDV order and writes them to WORK.
#
# With `.sas_src` the SAS text is parsed and analysed as in sas_run(): the
# declarations, the variables and their attributes must equal the analysis.
# A function that is the translation of that text (`translated`, sas_script()
# and sas_run()) places its NOTEs, and a data error re-runs the step row by
# row from the SAS text (the engine's fallback, run.R), so the log follows
# the program path.
#
# A function written by hand, or a translated one edited, runs as written:
# never a re-run from `.sas_src`, which only gives the source echo and the
# declarations (without it the shell runs a SAS text made of the
# declarations only, DATA, SET or MERGE, BY, with no echo). The merged
# messages are written without places (log_program_placeless()), the
# data-error NOTEs without line and column; the lines that follow a data
# error, which only a row-by-row run gives (the values of the variables),
# are replaced by an R warning of class `sasonr_data_error`.  Values never
# depend on the log.
#
# Supported: one SET or one MERGE statement (at the top of the step, or the
# SET/BY of a DOW loop), data set options IN= only (on the inputs; KEEP=,
# DROP= and RENAME= on the outputs), BY without DESCENDING, END= on SET,
# implicit output or OUTPUT with sas_data_output() (several calls, to one or
# more data sets), CALL SYMPUTX/SYMPUT with sas_macro_symputx()/sas_macro_symput().
# Everything else fails loud.

# ---- the step recorder (section 9.2) ------------------------------------------

# The current recorder (dplyr's context.R pattern): set by the shell of
# sas_data_step() (ds_form_exec()) around the call of the step's function, or
# by sas_step() when no shell set one; read by the stages.
ds_rec_state <- new.env(parent = emptyenv())
ds_rec_state$cur <- NULL

# The shell around the function of the step (ds_form_exec()): the rows of a
# DOW step that fill the PDV variables the function does not compute.
ds_ctx_state <- new.env(parent = emptyenv())
ds_ctx_state$cur <- NULL

ds_rec_poke <- function(rec) {
  old <- ds_rec_state$cur
  ds_rec_state$cur <- rec
  invisible(old)
}

ds_rec_peek <- function(what) {
  rec <- ds_rec_state$cur
  if (is.null(rec)) {
    rlang::abort(
      paste0("`", what, "()` must be called in the function of `sas_data_step()`."),
      class = c("sasonr_error_outside_step", "sasonr_error")
    )
  }
  rec
}

# A recorder: the OUTPUT calls in a preallocated list that doubles when full
# (`n` used), so an append is O(1) and the step does work linear in its calls;
# `data`, the data sets of the step (NULL: not known, sas_step() alone);
# `shell`, set by ds_form_exec().
ds_rec_new <- function(data = NULL, shell = FALSE) {
  rec <- new.env(parent = emptyenv())
  rec$calls <- vector("list", 8L)
  rec$n <- 0L
  rec$symput <- list()
  rec$data <- data
  rec$shell <- shell
  rec$stepped <- FALSE
  rec
}

ds_rec_add <- function(rec, call) {
  n <- rec$n + 1L
  if (n > length(rec$calls)) {
    length(rec$calls) <- 2L * length(rec$calls)
  }
  rec$calls[[n]] <- call
  rec$n <- n
  invisible()
}

# The result of a step from its recorder: per output data set list(data,
# keep, drop, rename, attrs).  The rows of all the calls that write a data set
# combined once (vctrs) and ordered once by (row of the step, call): the
# order of the DATA step, each iteration running its OUTPUT statements in
# turn.  Without a call every data set of the step takes the
# rows of `x`, the data frame the function gave (implicit output).
ds_rec_result <- function(rec, x) {
  force(x)
  data <- rec$data
  calls <- rec$calls[seq_len(rec$n)]
  outputs <- list()
  if (!length(calls)) {
    if (length(data)) {
      if (!is.data.frame(x)) {
        ds_form_fail(
          "The function of the DATA step must return the data frame of the step, ",
          "or write its rows with sas_data_output()."
        )
      }
      x <- ds_ctx_fill(x)
      if (inherits(x, "grouped_df")) {
        x <- dplyr::ungroup(x)
      }
      for (nm in data) {
        outputs[[nm]] <- list(data = x)
      }
    }
  } else {
    to <- lapply(calls, `[[`, "to")
    names_all <- unique(unlist(lapply(to, function(t) t %||% data), use.names = FALSE))
    if (!is.null(data)) {
      extra <- setdiff(names_all, data)
      if (length(extra)) {
        ds_form_fail(
          "sas_data_output() writes ",
          paste(toupper(extra), collapse = ", "),
          ", not a data set of `data` (",
          if (length(data)) paste(toupper(data), collapse = ", ") else "_NULL_",
          ")."
        )
      }
      names_all <- data
    }
    for (nm in names_all) {
      hit <- which(vapply(to, function(t) is.null(t) || nm %in% t, NA))
      outputs[[nm]] <- ds_rec_merge(calls[hit], nm, x)
    }
  }
  structure(list(outputs = outputs, symput = rec$symput), class = "sasonr_ds_result")
}

# The rows a program-path vectorised step writes through sas_data_output():
# the output data set's variables in PDV order, renamed as its RENAME= says.
ds_prog_output <- function(o, nm) {
  d <- o$data
  if (!is.null(o$keep)) {
    d <- d[intersect(tolower(o$keep), names(d))]
  }
  if (!is.null(o$drop)) {
    d <- d[setdiff(names(d), tolower(o$drop))]
  }
  if (!is.null(o$rename)) {
    fail <- function(what) ds_form_fail("WORK.", toupper(nm), ": ", what, ".")
    ren <- ds_form_rename(o$rename, names(d), fail)
    names(d) <- unname(ren[names(d)])
  }
  if (anyDuplicated(names(d))) {
    ds_form_fail("WORK.", toupper(nm), ": RENAME gives two variables the same name.")
  }
  d
}

# The rows of the calls `calls` to data set `nm`, in (row, call) order, and
# the arguments they give (each argument the same wherever it is given).
ds_rec_merge <- function(calls, nm, x) {
  args <- list()
  for (a in c("keep", "drop", "rename", "attrs")) {
    vals <- lapply(calls, function(cl) ds_out_arg(cl[[a]], nm))
    vals <- vals[!vapply(vals, is.null, NA)]
    if (length(vals) > 1L && !all(vapply(vals[-1L], identical, NA, vals[[1L]]))) {
      ds_form_fail(
        "The sas_data_output() calls for ",
        toupper(nm),
        " give different `",
        a,
        "`; give it once, or the same in each call."
      )
    }
    if (length(vals)) {
      args[[a]] <- vals[[1L]]
    }
  }
  if (!length(calls)) {
    # a data set that no call writes: no rows, the columns of the step
    d <- if (is.data.frame(x)) vctrs::vec_slice(dplyr::ungroup(ds_ctx_fill(x)), 0L)
    if (is.null(d)) {
      ds_form_fail("No sas_data_output() call writes ", toupper(nm), ".")
    }
    return(c(list(data = d), args))
  }
  if (length(calls) == 1L) {
    return(c(list(data = calls[[1L]]$data), args))
  }
  parts <- lapply(calls, `[[`, "data")
  # the program path keeps the row number `.r` in the rows; it orders rows
  # across calls even when a subsetting IF or DELETE removed rows in between.
  # Without it (the procedure form), the positions of the calls must belong
  # to the same rows.
  have_r <- all(vapply(parts, function(p) ".r" %in% names(p), NA))
  n_rows <- vapply(calls, `[[`, 0L, "n")
  if (!have_r && any(n_rows != n_rows[1L])) {
    # the positions of the calls are rows of different data frames: the row
    # each one comes from is not known
    abort_unsupported_construct(paste0(
      "rows removed (filter(), a subsetting IF or DELETE) between two sas_data_output() calls for ",
      toupper(nm)
    ))
  }
  parts <- ds_rec_fill_cols(parts, nm)
  d <- tryCatch(
    vctrs::vec_rbind(!!!parts),
    vctrs_error_incompatible_type = function(e) {
      ds_form_fail(
        "The sas_data_output() calls for ",
        toupper(nm),
        " give a column with different types: ",
        conditionMessage(e)
      )
    }
  )
  pos <- if (have_r) {
    unlist(lapply(parts, function(p) p$.r), use.names = FALSE)
  } else {
    unlist(lapply(calls, `[[`, "pos"), use.names = FALSE)
  }
  # (radix order is stable: the rows of one input row keep the call order)
  d <- vctrs::vec_slice(d, order(pos, method = "radix"))
  n_pos <- if (have_r) max(pos, 1L) else n_rows[1L]
  c(list(data = d, copies = max(tabulate(pos, n_pos), 1L)), args)
}

# A column one call has and another not (a variable the step creates after
# an OUTPUT): missing in the rows of the earlier call, as in the program data
# vector (numeric `.`, character blank).
ds_rec_fill_cols <- function(parts, nm) {
  cols <- lapply(parts, names)
  all_cols <- unique(unlist(cols, use.names = FALSE))
  if (all(vapply(cols, function(cl) length(cl) == length(all_cols), NA))) {
    return(parts)
  }
  proto <- list()
  for (p in parts) {
    for (v in setdiff(names(p), names(proto))) {
      proto[[v]] <- vctrs::vec_slice(p[[v]], 0L)
    }
  }
  lapply(parts, function(p) {
    for (v in setdiff(all_cols, names(p))) {
      x <- proto[[v]]
      attributes(x) <- NULL
      p[[v]] <- if (is.character(x)) {
        rep("", nrow(p))
      } else if (is.double(x) || is.logical(x)) {
        rep(NA_real_, nrow(p))
      } else {
        ds_form_fail(
          "WORK.",
          toupper(nm),
          ": column ",
          v,
          " is ",
          class(proto[[v]])[1],
          "; a variable is character or double"
        )
      }
    }
    p
  })
}

# Argument `a` of sas_data_output() for data set `nm`: a value for every data
# set of the call, or a list named by data set.
ds_out_arg <- function(a, nm) {
  if (is.list(a) && !inherits(a, "sasonr_attrs") && !is.null(names(a))) {
    k <- match(nm, sub("^work[.]", "", tolower(names(a))))
    return(if (!is.na(k)) a[[k]])
  }
  a
}

#' Internal helpers of the DATA step procedure form
#'
#' `sas_rt_sum_acc()` is the value of `t = sum(t, x)` after the rows of `x`,
#' `t` starting missing (a sum in row order, one addition per row).
#' @param x A numeric vector.
#' @return The sum.
#' @keywords internal
#' @name sas_step_stages
NULL

# sas_step(x): the records of the stages of pipe `x` (not exported:
# sas_data_step() collects them after its function returns).
sas_step <- function(x) {
  cur <- ds_rec_state$cur
  if (!is.null(cur)) {
    # in the function of sas_data_step(): the shell collects
    if (!isTRUE(cur$shell) || isTRUE(cur$stepped)) {
      abort_unsupported_construct("a `sas_step()` inside another `sas_step()`")
    }
    cur$stepped <- TRUE
    # the pipe runs now (its stages append to the shell's recorder)
    force(x)
    return(ds_rec_result(cur, x))
  }
  rec <- ds_rec_new()
  old <- ds_rec_poke(rec)
  on.exit(ds_rec_poke(old), add = TRUE, after = FALSE)
  # the pipe runs now, with the recorder in place
  force(x)
  ds_rec_result(rec, x)
}

#' @export
print.sasonr_ds_result <- function(x, ...) {
  cat(
    "<sasonr DATA step result> outputs: ",
    if (length(x$outputs)) paste(toupper(names(x$outputs)), collapse = ", ") else "none",
    "; macro variables: ",
    if (length(x$symput)) paste(toupper(names(x$symput)), collapse = ", ") else "none",
    "\n",
    sep = ""
  )
  invisible(x)
}

# The rows on which a stage executes: SAS truth of `.when` (numeric) or a
# logical condition; NA is false.
ds_when_rows <- function(x, when) {
  if (rlang::quo_is_null(when)) {
    return(rep(TRUE, nrow(x)))
  }
  w <- ds_eval_rows(x, when)
  if (is.logical(w)) {
    w <- w %in% TRUE
  } else if (is.numeric(w)) {
    w <- sas_true(w)
  } else {
    rlang::abort(
      "`.when` must be a condition (logical, or a number: true when not missing and not 0).",
      class = "sasonr_error"
    )
  }
  rep_len(w, nrow(x))
}

ds_symput_stage <- function(x, dots, when, trim, what) {
  force(x)
  rec <- ds_rec_peek(what)
  if (!is.data.frame(x)) {
    rlang::abort(paste0("`", what, "()` takes the data frame of the step."), class = "sasonr_error")
  }
  nms <- names(dots)
  if (!length(dots) || is.null(nms) || any(!nzchar(nms))) {
    rlang::abort(paste0("`", what, "()` takes `name = value` pairs."), class = "sasonr_error")
  }
  x <- ds_ctx_fill(x)
  rows <- which(ds_when_rows(x, when))
  for (k in seq_along(dots)) {
    nm <- tolower(nms[k])
    if (!is.null(rec$symput[[nm]])) {
      # the last executed call wins: across two stages that needs the row
      # order of both, which the form does not keep
      abort_unsupported_construct(paste0(
        "the macro variable ",
        toupper(nm),
        " written by two CALL SYMPUT/SYMPUTX stages"
      ))
    }
    if (!length(rows)) {
      next
    }
    v <- ds_eval_rows(x, dots[[k]])
    if (!is.character(v) && !is.double(v)) {
      abort_unsupported_construct(paste0(
        "a ",
        what,
        "() value that is not character or double (",
        class(v)[1],
        ")"
      ))
    }
    v <- rep_len(v, nrow(x))
    # the call executes on each of `rows`; the value of the last one stays
    rec$symput[[nm]] <- list(name = nm, value = v[rows[length(rows)]], trim = trim)
  }
  x
}

#' CALL SYMPUTX and CALL SYMPUT in a DATA step
#'
#' `sas_macro_symputx()` and `sas_macro_symput()` write macro variables from a DATA step
#' in its procedure form (`sas_data_step()` with `set` or `merge`). They are
#' the CALL SYMPUTX and CALL SYMPUT routines. Put them in the pipe of the
#' step's function; `sas_data_step()` sets the macro variables after the
#' function returns. Outside a step they fail.
#'
#' * Each `name = value` pair is one call. The value is evaluated on the
#'   rows of `x` and must be character or numeric.
#' * With `.when` the call runs only on the rows where the condition holds,
#'   as `IF ... THEN CALL SYMPUTX(...)`. The value of the last call that ran
#'   stays.
#' * Two stages that write the same macro variable are not supported and
#'   fail.
#'
#' Read the macro variables of a session with [sas_macro_vars()].
#'
#' @param x The data frame of the step, in the pipe of the step's function.
#' @param ... `name = value` pairs: the name of the macro variable and the
#'   value, evaluated on the rows of `x`.
#' @param .when Rows on which the call runs (a condition evaluated on the
#'   rows of `x`); `NULL`: every row.
#' @return `x`, unchanged (the pipe goes on to the next stage).
#' @seealso [sas_data_output()], [sas_step_verbs] for `sas_data_step()`.
#' @examples
#' s <- sas_session(
#'   work = list(
#'     dm = data.frame(usubjid = c("01-001", "01-002", "01-003"), aval = c(3, NA, 2))
#'   )
#' )
#' s |>
#'   sas_data_step(
#'     data = "_null_",
#'     set = "dm",
#'     end = "eof",
#'     \(df) {
#'       df |>
#'         sas_macro_symputx(lastpos = usubjid, .when = sas_gt(aval, 0)) |>
#'         sas_macro_symputx(n = as.numeric(dplyr::row_number()), .when = eof)
#'     }
#'   )
#' # the last row where AVAL is above 0
#' sas_macro_vars(s)$lastpos
#' # "01-003"
#' # the number of rows, set on the last row only
#' sas_macro_vars(s)$n
#' # "3"
#' @export
sas_macro_symputx <- function(x, ..., .when = NULL) {
  ds_symput_stage(x, rlang::enquos(...), rlang::enquo(.when), TRUE, "sas_macro_symputx")
}

#' @rdname sas_macro_symputx
#' @export
sas_macro_symput <- function(x, ..., .when = NULL) {
  ds_symput_stage(x, rlang::enquos(...), rlang::enquo(.when), FALSE, "sas_macro_symput")
}

#' Write rows to an output data set of a DATA step
#'
#' `sas_data_output()` is the OUTPUT statement of a DATA step written in its
#' procedure form: `sas_data_step()` with `set` or `merge` and a function of
#' one data frame (the form is being designed; its other stages are internal
#' for now). The rows of `x` go to the output data sets `name`.
#'
#' * Without `.when` every row goes out. With `.when` only the rows where the
#'   condition holds go out, as an `OUTPUT` statement after an `IF`.
#' * Without `name` the rows go to every data set of `data`, as `OUTPUT;`.
#' * A step whose function calls `sas_data_output()` nowhere writes every row
#'   it returns to every data set of `data` (the implicit output at the end of
#'   each iteration).
#' * Several calls may write to the same data set, with `dplyr::mutate()`
#'   stages between them. The data set gets the rows in the order the step
#'   writes them: by input row, and for one row in the order of the calls.
#'   No rows may be removed between two such calls.
#'
#' The step decides the order of the columns: the variables of the input
#' data sets first, in their order, then the new variables (the order of the
#' program data vector). Columns whose names start with a dot are helper
#' columns and never go out. Character values reach the function with their
#' trailing blanks, as sasonr stores them; compare them with [sas_eq()].
#' Variables that the step creates take their attributes from `attrs` (the
#' LENGTH, FORMAT, INFORMAT, LABEL and ATTRIB statements), variables of the
#' input data sets keep theirs.
#'
#' `keep`, `drop`, `rename` and `attrs` describe a data set: give them in one
#' of the calls that write it, or the same in each. With several data sets in
#' `name` a value applies to each of them; a list named by data set gives
#' each its own.
#'
#' @param x The data frame of the step, in the pipe of the step's function.
#' @param name The output data sets (of `data` of `sas_data_step()`); `NULL`:
#'   all of them.
#' @param keep,drop Variables to keep or to drop (character vectors), as the
#'   KEEP and DROP statements or the KEEP= and DROP= data set options.
#' @param rename New names of output variables, `c(new = "old")`, as the
#'   RENAME statement or the RENAME= data set option (`keep` and `drop` name
#'   the variables before they are renamed).
#' @param attrs Attributes of output variables, `sas_attrs()` (by the names
#'   before they are renamed).
#' @param .when The rows that go out: a condition evaluated on the rows of
#'   `x` (logical, or numeric with SAS truth); `NULL`: every row.
#' @return `x`, unchanged (the pipe goes on to the next stage).
#' @seealso [sas_step_verbs] for `sas_data_step()`.
#' @examples
#' s <- sas_session(work = list(lb = data.frame(id = c(1, 2, 3), aval = c(5, 12, 8))))
#' s |>
#'   sas_data_step(
#'     data = c("high", "all"),
#'     set = "lb",
#'     \(df) {
#'       df |>
#'         dplyr::mutate(flag = sas_if_else(sas_gt(aval, 7) ~ 1, .else = 0)) |>
#'         sas_data_output("high", .when = flag == 1) |>
#'         sas_data_output("all", drop = "flag")
#'     }
#'   )
#' # the rows with AVAL above 7
#' sas_work(s)$high$id
#' # 2 3
#'
#' # two OUTPUT statements in one step: each row twice, the second time with
#' # TRTN set to 4
#' s |>
#'   sas_data_step(
#'     data = "both",
#'     set = "lb",
#'     \(df) {
#'       df |>
#'         dplyr::mutate(trtn = 1) |>
#'         sas_data_output() |>
#'         dplyr::mutate(trtn = 4) |>
#'         sas_data_output()
#'     }
#'   )
#' sas_work(s)$both$trtn
#' # 1 4 1 4 1 4
#' @export
sas_data_output <- function(
  x,
  name = NULL,
  keep = NULL,
  drop = NULL,
  rename = NULL,
  attrs = NULL,
  .when = NULL
) {
  when <- rlang::enquo(.when)
  force(x)
  rec <- ds_rec_peek("sas_data_output")
  if (!is.data.frame(x)) {
    rlang::abort("`sas_data_output()` takes the data frame of the step.", class = "sasonr_error")
  }
  if (
    !is.null(name) && (!is.character(name) || !length(name) || anyNA(name) || any(!nzchar(name)))
  ) {
    rlang::abort(
      "`name` of `sas_data_output()` takes data set names (strings), or `NULL` for all.",
      class = "sasonr_error"
    )
  }
  to <- if (!is.null(name)) unique(sub("^work[.]", "", tolower(name)))
  ds_out_check_args(keep, drop, rename, attrs, to)
  xo <- ds_ctx_fill(x)
  if (inherits(xo, "grouped_df")) {
    xo <- dplyr::ungroup(xo)
  }
  pos <- which(ds_when_rows(xo, when))
  ds_rec_add(
    rec,
    list(
      to = to,
      data = vctrs::vec_slice(xo, pos),
      pos = pos,
      n = nrow(xo),
      keep = keep,
      drop = drop,
      rename = rename,
      attrs = attrs
    )
  )
  x
}

# The arguments of sas_data_output() that describe data sets: a value, or a
# list named by the data sets of the call.
ds_out_check_args <- function(keep, drop, rename, attrs, to) {
  bad <- function(what) {
    rlang::abort(
      paste0(
        "`",
        what,
        "` of `sas_data_output()` ",
        "takes ",
        switch(
          what,
          keep = ,
          drop = "variable names as strings",
          rename = "`c(new = \"old\")`",
          attrs = "`sas_attrs()`"
        ),
        ", or a list of them named by data set."
      ),
      class = "sasonr_error"
    )
  }
  ok <- list(
    keep = function(v) is.character(v),
    drop = function(v) is.character(v),
    rename = function(v) {
      is.character(v) && !is.null(names(v)) && all(nzchar(names(v))) && !anyNA(v)
    },
    attrs = function(v) inherits(v, "sasonr_attrs")
  )
  vals <- list(keep = keep, drop = drop, rename = rename, attrs = attrs)
  for (a in names(vals)) {
    v <- vals[[a]]
    if (is.null(v)) {
      next
    }
    if (is.list(v) && !inherits(v, "sasonr_attrs")) {
      nms <- tolower(names(v))
      if (is.null(names(v)) || any(!nzchar(nms)) || (!is.null(to) && !all(nms %in% to))) {
        bad(a)
      }
      for (e in v) {
        if (!is.null(e) && !ok[[a]](e)) bad(a)
      }
    } else if (!ok[[a]](v)) {
      bad(a)
    }
  }
  invisible()
}

#' Variable attributes of the output data sets of a DATA step
#'
#' `sas_attrs()` gives the attributes that the LENGTH, FORMAT, INFORMAT,
#' LABEL and ATTRIB statements give to output variables. It is the `attrs`
#' argument of [sas_data_output()]. Each argument is `variable = sas_char()`
#' or `variable = sas_num()`.
#'
#' * `sas_char()` describes a character variable, `sas_num()` a numeric one.
#'   The type must be the type of the column.
#' * An attribute left `NULL` is not given by a statement. It comes from the
#'   input data set, or for a new variable from its first assignment
#'   (numeric: length 8; character: the length of the value).
#' * With `.sas_src` in `sas_data_step()` the attributes must equal those of
#'   the SAS text, or the step fails. Without it, a new character variable
#'   needs its length here.
#'
#' @param ... `variable = sas_char()` or `variable = sas_num()`, named by the
#'   output variables (by their names before a rename).
#' @param length The length: 1 to 32767 for a character variable, 3 to 8 for a
#'   numeric one.
#' @param label The variable label.
#' @param format The format, as text (for example `"5.1"`).
#' @param informat The informat, as text.
#' @param cols The column range `c(first, last)`.
#' @param decimals The number of decimals of a column input item.
#' @param modifier The INPUT modifier: `""`, `":"`, `"&"` or `"~"`.
#' @param line The input line: an integer (`#n`) or `"+k"` (`/`).
#' @param at,skip The column pointer `@n` or `+n`.
#' @param after The text of `@'text'`.
#' @return `sas_attrs()`: an attribute list for `attrs` of
#'   [sas_data_output()]. `sas_char()`, `sas_num()`: a `sas_var_spec`
#'   descriptor.
#' @seealso [sas_data_output()], [sas_input_spec()], [sas_step_verbs] for
#'   `sas_data_step()`.
#' @examples
#' s <- sas_session(work = list(dm = data.frame(age = c(45, 70))))
#' s |>
#'   sas_data_step(
#'     data = "q",
#'     set = "dm",
#'     \(df) {
#'       df |>
#'         dplyr::mutate(g = "abc") |>
#'         sas_data_output(
#'           "q",
#'           attrs = sas_attrs(g = sas_char(length = 5, label = "G"), age = sas_num(label = "Age"))
#'         )
#'     }
#'   )
#' # LENGTH g $5 and LABEL g = 'G': the length is 5
#' sas_meta(s)$q$len$g
#' # 5
#' # the label of g
#' sas_meta(s)$q$labels$g
#' # "G"
#' # the value is padded to the length
#' sas_work(s, trim = FALSE)$q$g[1]
#' # "abc  "
#' @export
sas_attrs <- function(...) {
  a <- list(...)
  nm <- names(a)
  if (length(a) && (is.null(nm) || any(!nzchar(nm)))) {
    rlang::abort(
      "`sas_attrs()` takes `variable = sas_char()` or `sas_num()`.",
      class = "sasonr_error"
    )
  }
  ok <- vapply(
    a,
    function(v) {
      S7::S7_inherits(v, sas_var_spec)
    },
    NA
  )
  if (!all(ok)) {
    rlang::abort("`sas_attrs()` takes `sas_char()` or `sas_num()` values.", class = "sasonr_error")
  }
  a <- lapply(a, function(v) {
    if (!is.null(v@name)) {
      rlang::abort(
        "`sas_attrs()` accepts length, format, informat and label only, not `name`.",
        class = "sasonr_error"
      )
    }
    if (!is.null(v@cols)) {
      rlang::abort(
        "`sas_attrs()` accepts length, format, informat and label only, not `cols`.",
        class = "sasonr_error"
      )
    }
    if (!is.null(v@decimals)) {
      rlang::abort(
        "`sas_attrs()` accepts length, format, informat and label only, not `decimals`.",
        class = "sasonr_error"
      )
    }
    if (nzchar(v@modifier)) {
      rlang::abort(
        "`sas_attrs()` accepts length, format, informat and label only, not `modifier`.",
        class = "sasonr_error"
      )
    }
    if (
      !is.null(v@line) ||
        !is.null(v@at) ||
        !is.null(v@skip) ||
        !is.null(v@after) ||
        (is.list(v@pointers) && length(v@pointers) > 0L)
    ) {
      rlang::abort(
        "`sas_attrs()` accepts length, format, informat and label only, not an input pointer.",
        class = "sasonr_error"
      )
    }
    if (isTRUE(v@named)) {
      rlang::abort(
        "`sas_attrs()` accepts length, format, informat and label only, not `named`.",
        class = "sasonr_error"
      )
    }
    structure(
      list(
        type = v@type,
        len = v@length,
        label = v@label,
        format = v@format,
        informat = v@informat
      ),
      class = "sasonr_var_attr"
    )
  })
  names(a) <- tolower(nm)
  structure(a, class = "sasonr_attrs")
}

#' @rdname sas_attrs
#' @export
sas_char <- function(
  length = NULL,
  informat = NULL,
  format = NULL,
  label = NULL,
  cols = NULL,
  modifier = "",
  line = NULL,
  at = NULL,
  skip = NULL,
  after = NULL
) {
  if (
    !is.null(length) &&
      (!is.numeric(length) ||
        length(length) != 1L ||
        is.na(length) ||
        length < 1 ||
        length > 32767)
  ) {
    rlang::abort(
      "`length` of `sas_char()` must be a number from 1 to 32767.",
      class = "sasonr_error"
    )
  }
  sas_var_spec(
    type = "char",
    length = length,
    informat = informat,
    format = format,
    label = label,
    cols = cols,
    decimals = NULL,
    modifier = modifier,
    line = line,
    at = at,
    skip = skip,
    after = after
  )
}

#' @rdname sas_attrs
#' @export
sas_num <- function(
  informat = NULL,
  format = NULL,
  label = NULL,
  length = NULL,
  cols = NULL,
  decimals = NULL,
  modifier = "",
  line = NULL,
  at = NULL,
  skip = NULL,
  after = NULL
) {
  if (
    !is.null(length) &&
      (!is.numeric(length) || length(length) != 1L || is.na(length) || length < 3 || length > 8)
  ) {
    rlang::abort("`length` of `sas_num()` must be a number from 3 to 8.", class = "sasonr_error")
  }
  sas_var_spec(
    type = "num",
    length = length,
    informat = informat,
    format = format,
    label = label,
    cols = cols,
    decimals = decimals,
    modifier = modifier,
    line = line,
    at = at,
    skip = skip,
    after = after
  )
}

#' @rdname sas_step_stages
#' @export
sas_rt_sum_acc <- function(x) {
  x <- as.numeric(x)
  acc <- NA_real_
  # SUM() of missing values only gives a missing value and counts in the
  # "Missing values were generated" NOTE (a special missing result does not)
  miss <- 0L
  for (v in x) {
    if (has_subnormal(acc + v)) {
      abort_subnormal("a sum statement")
    }
    acc <- fn_layer_impl[["sum"]](acc, v)
    if (sas_miss_code(acc) %in% 1L) {
      miss <- miss + 1L
    }
  }
  if (miss > 0L) {
    log_place("mv.generated", at = NULL, n = miss)
  }
  # with `.sas_src` the program path writes the NOTE with its place (the step
  # is re-run row by row)
  if (anyNA(x)) {
    ds_form_needs_rerun()
  }
  acc
}

# A result the procedure form with `.sas_src` cannot log (a missing value
# generated, a data error): the step is re-run row by row from its SAS text.
ds_form_needs_rerun <- function() {
  rt <- rt_diag()
  rt$mv_rerun <- TRUE
  invisible()
}

# ---- the shell (section 9.1) ---------------------------------------------------

# The BY variables of `by` (a name, c() of names, or strings), lower case.
ds_form_by <- function(e) {
  if (is.null(e)) {
    return(character())
  }
  items <- if (is.call(e) && identical(e[[1]], as.name("c"))) as.list(e)[-1] else list(e)
  out <- vapply(
    items,
    function(x) {
      if (is.symbol(x)) {
        as.character(x)
      } else if (rlang::is_string(x)) {
        x
      } else {
        NA_character_
      }
    },
    ""
  )
  if (anyNA(out)) {
    abort_unsupported_construct(
      "a BY argument other than variable names (DESCENDING) in the procedure form"
    )
  }
  tolower(out)
}

# The BY argument of the function-of-work form of sas_data_step(): variables
# (or `desc(variable)`) and their order.  The procedure form has its own
# parser above; this one also accepts DESCENDING for the program-path check.
ds_data_step_by <- function(e) {
  if (is.null(e)) {
    return(NULL)
  }
  items <- if (is.call(e) && identical(e[[1]], as.name("c"))) as.list(e)[-1] else list(e)
  vars <- character(length(items))
  descending <- rep(FALSE, length(items))
  for (k in seq_along(items)) {
    x <- items[[k]]
    if (is.symbol(x)) {
      vars[k] <- as.character(x)
    } else if (rlang::is_string(x)) {
      vars[k] <- x
    } else if (
      is.call(x) &&
        identical(x[[1]], as.name("desc")) &&
        length(x) == 2L &&
        is.symbol(x[[2]])
    ) {
      vars[k] <- as.character(x[[2]])
      descending[k] <- TRUE
    } else {
      abort_unsupported_construct(
        "a BY argument other than variable names or desc(variable)"
      )
    }
  }
  list(vars = tolower(vars), descending = descending, notsorted = FALSE)
}

# The submission of a step of the procedure form (sas_data_step() with `set`
# or `merge`, which submits it): with `.sas_src` its SAS text, else the SAS
# text of the declarations without echo and places (ds_form_skeleton()), and
# the shell as the step's code.  list(text, line, code, echo).
ds_form_plan <- function(session, data, fn, .sas_src, set, merge, by, end, dow) {
  if (!is.null(.sas_src) && !inherits(.sas_src, "sas_src")) {
    rlang::abort(
      "`.sas_src` must come from `sas_src()` (the source of the DATA step).",
      class = "sasonr_error"
    )
  }
  sas_src_check_unresolved(session, .sas_src)
  spec <- ds_form_spec(session, data, fn, .sas_src, set, merge, by, end, dow)
  code <- list(rlang::call2(ds_form_exec, quote(work), quote(.symtab), spec))
  if (spec$src) {
    list(
      text = .sas_src$text,
      line = .sas_src$lines[1],
      code = code,
      echo = TRUE,
      src = .sas_src
    )
  } else {
    list(text = ds_form_skeleton(spec), line = 1L, code = code, echo = FALSE)
  }
}

# The declarations of a step checked (against `.sas_src` when given): the
# specification the shell runs (ds_form_exec()).
ds_form_spec <- function(
  session,
  data,
  fn,
  .sas_src,
  set,
  merge,
  by,
  end,
  dow,
  step = NULL,
  translated = FALSE
) {
  if (!is.function(fn) || length(formals(fn)) != 1L) {
    rlang::abort(
      "`fn` must be a function of one data frame (`\\(df) ...`).",
      class = "sasonr_error"
    )
  }
  if (!is.null(set) && !is.null(merge)) {
    rlang::abort("Give `set` or `merge`, not both.", class = "sasonr_error")
  }
  if (!rlang::is_bool(dow)) {
    rlang::abort("`dow` must be TRUE or FALSE.", class = "sasonr_error")
  }
  kind <- if (!is.null(set)) "set" else "merge"
  inputs <- ds_form_inputs(kind, if (kind == "set") set else merge)
  if (!is.null(end) && (kind != "set" || !rlang::is_string(end))) {
    rlang::abort(
      "`end` names the END= variable of a SET statement (a string).",
      class = "sasonr_error"
    )
  }
  if (kind == "merge" && !length(by)) {
    abort_unsupported_construct("MERGE without BY in the procedure form")
  }
  if (dow && (kind != "set" || !length(by))) {
    rlang::abort(
      "`dow = TRUE` is a DO UNTIL (LAST.x) loop around SET and BY: give `set` and `by`.",
      class = "sasonr_error"
    )
  }
  src <- !is.null(.sas_src) || !is.null(step)
  # a text that calls a macro is resolved only when the step runs (the macro
  # runs once, with what it writes and sets): its checks wait for that text
  # (ds_form_spec_resolve())
  pending <- is.null(step) && src && sas_src_calls_macro(.sas_src)
  step <- if (!is.null(step)) {
    ds_form_check_step(step, data, kind, inputs, by, end, dow)
  } else if (src && !pending) {
    ds_form_check_src(sas_src_resolved(session, .sas_src), data, kind, inputs, by, end, dow)
  }
  names_in <- vapply(inputs, `[[`, "", "name")
  # (a lookup per input, not a sorted list of all of WORK per step)
  in_work <- vapply(
    names_in,
    function(nm) {
      !is.na(nm) &&
        nzchar(nm) &&
        !startsWith(nm, ".") &&
        exists(nm, envir = session$work, inherits = FALSE)
    },
    NA
  )
  missing_in <- names_in[!in_work]
  # with the SAS text the program path writes the ERROR of a data set that
  # does not exist
  if (length(missing_in) && !src) {
    abort_unsupported_construct(paste0(
      "the procedure form reading a data set that is not in WORK (",
      toupper(missing_in[1]),
      ")"
    ))
  }
  list(
    kind = kind,
    inputs = inputs,
    by = by,
    end = if (!is.null(end)) tolower(end),
    dow = dow,
    fn = fn,
    data = setdiff(tolower(data), "_null_"),
    src = src,
    # the function is the translation of the SAS text (sas_script()): it
    # works on the stored variable names, places its own log messages and
    # leaves a data error to the row-by-row re-run, as the program path does
    translated = isTRUE(translated),
    line = step$line,
    # the attributes the step's statements give (sas_attrs() lists them)
    stmt_attrs = if (src && !pending) ds_form_stmt_attrs(step$stmts),
    # what the declarations assume about the inputs (their metadata now)
    in_meta = session$meta[names_in],
    pending = pending,
    args = if (pending) list(data = data, set = set, merge = merge, by = by, end = end, dow = dow)
  )
}

# Spec `sp` of a step whose `.sas_src` calls a macro (`pending`), checked and
# completed with step `step` parsed from the text the macro processor gave
# when the step runs (run.R).
ds_form_spec_resolve <- function(session, sp, step) {
  a <- sp$args
  out <- ds_form_spec(
    session,
    a$data,
    sp$fn,
    NULL,
    a$set,
    a$merge,
    a$by,
    a$end,
    a$dow,
    step = step,
    translated = sp$translated
  )
  out$in_meta <- sp$in_meta
  out
}

# The SAS text of the declarations of a step written without `.sas_src`: the
# program path runs it (read and data set NOTEs, syntax-check mode, SYSERR)
# with the shell as its code, without source echo.
ds_form_skeleton <- function(spec) {
  outs <- if (length(spec$data)) paste(spec$data, collapse = " ") else "_null_"
  dss <- vapply(
    spec$inputs,
    function(i) paste0(i$name, if (!is.na(i$in_var)) paste0("(in=", i$in_var, ")")),
    ""
  )
  paste0(
    "data ",
    outs,
    "; ",
    spec$kind,
    " ",
    paste(dss, collapse = " "),
    if (!is.null(spec$end)) paste0(" end=", spec$end),
    "; ",
    if (length(spec$by)) paste0("by ", paste(spec$by, collapse = " "), "; "),
    "run;"
  )
}

# The data sets of `set`/`merge` (names or sas_dataset() texts), parsed as the
# SET/MERGE statement parses them: list(name, in_var).
ds_form_inputs <- function(kind, x) {
  if (inherits(x, "sas_dataset")) {
    x <- list(x)
  }
  if (is.character(x) && !inherits(x, "sas_dataset")) {
    x <- as.list(x)
  }
  if (!is.list(x) || !length(x)) {
    rlang::abort(
      paste0("`", kind, "` takes data set names or `sas_dataset()` (a list for several)."),
      class = "sasonr_error"
    )
  }
  txt <- vapply(x, function(d) unclass(d)[1], "")
  p <- sas_parse(paste0("data _null_; ", kind, " ", paste(txt, collapse = " "), "; run;"))
  st <- p$steps[[1]]$stmts[[1]]
  lapply(st$datasets, ds_form_input_fields)
}

# The DATA step of `.sas_src` must declare what the arguments say: its
# outputs, one reader statement of `kind` over the same data sets and IN=
# variables (at the top of the step, or the SET/BY of a DOW loop exactly when
# `dow`), the same BY variables and END= variable.  Returns the parsed step.
ds_form_check_src <- function(src, data, kind, inputs, by, end, dow) {
  p <- sas_parse(src$text)
  if (length(p$steps) != 1L || !identical(p$steps[[1]]$type, "data")) {
    abort_unsupported_construct("a `.sas_src` that is not one DATA step")
  }
  ds_form_check_step(p$steps[[1]], data, kind, inputs, by, end, dow)
}

# The code of a translated step in its declared-input form (sas_run(): the
# call its script makes, codegen_form.R): the shell with the function of the
# translation.  The inputs' attributes are those before the step.
ds_form_exprs <- function(session, step, form) {
  fn <- eval(form$fn, asNamespace("sasonr"))
  d <- ds_form_decl(form)
  spec <- ds_form_spec(
    session,
    form$data,
    fn,
    NULL,
    d$set,
    d$merge,
    form$by,
    form$end,
    form$dow,
    step = step,
    translated = TRUE
  )
  list(rlang::call2(ds_form_exec, quote(work), quote(.symtab), spec))
}

# The shell at run time (the code of the step in the program path): read the
# inputs, call the function, check and write the outputs, set the macro
# variables.  `work`, `symtab`: the step's WORK and macro symbol table.
ds_form_exec <- function(work, symtab, spec) {
  ds_ctx_state$check <- NULL
  rd <- ds_form_read(work, spec, symtab)
  if (!is.null(rd$in_meta)) {
    spec$in_meta <- rd$in_meta
  }
  if (!spec$translated) {
    ds_form_check_eq(spec$fn, rd$df)
  }
  old <- ds_ctx_state$cur
  ds_ctx_state$cur <- if (spec$dow) list(dow = ds_form_dow_rows(rd$df, spec$by))
  on.exit(ds_ctx_state$cur <- old, add = TRUE)
  # the recorder of this step: the stages append to it, the result is
  # collected once the function has returned (sas_step() at its end is
  # optional); nothing is written before the result is complete
  if (!is.null(ds_rec_state$cur)) {
    abort_unsupported_construct("a DATA step in the function of another DATA step")
  }
  rec <- ds_rec_new(spec$data, shell = TRUE)
  old_rec <- ds_rec_poke(rec)
  on.exit(ds_rec_poke(old_rec), add = TRUE)
  res <- spec$fn(rd$df)
  if (!inherits(res, "sasonr_ds_result")) {
    res <- ds_rec_result(rec, res)
  }
  ds_rec_poke(old_rec)
  ds_ctx_state$cur <- old
  ses <- sas_rt_active()
  outs <- list()
  for (nm in spec$data) {
    outs[[nm]] <- ds_form_output(res$outputs[[nm]], ses$meta[[nm]], rd, spec, nm)
  }
  rt <- rt_diag()
  if (spec$translated) {
    # the translation places its NOTEs (`.at`), as the program path's
    # vectorised code does: only a data error re-runs it row by row from its
    # SAS text
    if (isTRUE(rt$err) || isTRUE(rt$mv_rerun)) {
      rt$mv_rerun <- TRUE
      if (isTRUE(getOption("sasonr.check_form", FALSE))) {
        ds_ctx_state$check <- list(session = ses, data = lapply(outs, `[[`, "data"))
      }
      return(invisible())
    }
  } else {
    # a function written (or edited) by hand runs as written, with or without
    # `.sas_src`: its messages are placeless, never a re-run from the SAS text
    ds_form_placeless_errors(rt)
  }
  for (nm in names(outs)) {
    work[[nm]] <- outs[[nm]]$data
    if (!spec$src) {
      ses$meta[[nm]] <- outs[[nm]]$meta
    }
  }
  for (r in res$symput) {
    sas_rt_symput(symtab, r$name, r$value, trim = r$trim)
  }
  invisible()
}

# A step without `.sas_src` cannot be re-run row by row: its data-error
# NOTEs (without line and column) go to the log as they are (run.R writes
# `rt$notes`) and the merged NOTEs without places (log_emit_places()).  What
# only a row-by-row run writes after a data error (the values of the
# variables, `_ERROR_=1`) is an R warning instead.
ds_form_placeless_errors <- function(rt) {
  if (isTRUE(rt$err)) {
    notes <- unique(rt$notes)
    rlang::warn(
      c(
        "A data error in a DATA step function written by hand.",
        i = paste(
          "The log has its NOTEs without line and column; the values of the",
          "variables that follow them in a row-by-row run are not written."
        ),
        stats::setNames(notes, rep("*", length(notes)))
      ),
      class = "sasonr_data_error",
      note = notes
    )
    rt$err <- FALSE
  }
  rt$mv_rerun <- FALSE
  invisible()
}

# options(sasonr.check_form = TRUE): a step with `.sas_src` that was re-run
# from its SAS text (ds_form_exec()) must leave in WORK the values its
# function gave, or the step fails (the function and the SAS text disagree).
# Called by the engine after the end of every step.
ds_form_check_rerun <- function(session) {
  st <- ds_ctx_state$check
  if (is.null(st) || !identical(st$session, session)) {
    return(invisible())
  }
  ds_ctx_state$check <- NULL
  for (nm in names(st$data)) {
    want <- st$data[[nm]]
    got <- get0(nm, envir = session$work, inherits = FALSE)
    m <- session$meta[[nm]]
    fail <- function(what) {
      ds_form_fail(
        "WORK.",
        toupper(nm),
        ": the function of the step and its `.sas_src` (run row by row) give different ",
        what,
        "."
      )
    }
    if (is.null(got) || !identical(tolower(names(got)), names(want)) || nrow(got) != nrow(want)) {
      fail("columns or rows")
    }
    for (j in seq_along(want)) {
      a <- want[[j]]
      b <- got[[j]]
      attributes(a) <- NULL
      attributes(b) <- NULL
      v <- names(want)[j]
      if (is.numeric(a) && isTRUE((m@lengths[[match(v, m@names)]] %||% 8L) < 8L)) {
        a <- sas_num_store(a, m@lengths[[match(v, m@names)]])
      }
      same <- if (is.character(a)) {
        identical(a, b)
      } else {
        ca <- sas_miss_code(a)
        cb <- sas_miss_code(b)
        identical(ca, cb) && identical(a[is.na(ca)], b[is.na(cb)])
      }
      if (!same) {
        fail(paste0("values of ", v))
      }
    }
  }
  invisible()
}

# `==` or `!=` on a character column in the function of the step compares
# the values with their trailing blanks (the function gets them as stored):
# a warning, once per R session, that points to sas_eq().
ds_form_check_eq <- function(fn, df) {
  chr <- names(df)[vapply(df, is.character, NA)]
  if (!length(chr)) {
    return(invisible())
  }
  hit <- NULL
  walk <- function(e) {
    if (!is.null(hit) || !is.call(e)) {
      return()
    }
    args <- as.list(e)[-1]
    args <- args[!vapply(args, rlang::is_missing, NA)]
    if (is.symbol(e[[1]]) && as.character(e[[1]]) %in% c("==", "!=")) {
      for (a in args) {
        if (is.symbol(a) && as.character(a) %in% chr) {
          hit <<- as.character(a)
          return()
        }
      }
    }
    for (a in args) {
      walk(a)
    }
  }
  walk(body(fn))
  if (!is.null(hit)) {
    rlang::warn(
      c(
        paste0(
          "`==` or `!=` on the character column `",
          hit,
          "` in the function of a DATA step compares its trailing blanks."
        ),
        i = "Character values keep the blanks that pad them to their length; use `sas_eq()`."
      ),
      class = "sasonr_form_eq",
      .frequency = "once",
      .frequency_id = "sasonr_form_eq"
    )
  }
  invisible()
}

# The data frame the function receives: the inputs combined as the reader
# statement reads them, the automatic variables added (FIRST./LAST., IN=,
# END=), the variables named and attributed as in WORK's metadata, character
# values as stored (padded with blanks to their length).
ds_form_where <- function(df, text, symtab = NULL) {
  cl <- rlang::call2(
    "filter",
    quote(df),
    rlang::call2(
      "sas_rt_where_cond",
      rlang::call2("sas_expr", text)
    ),
    .ns = "dplyr"
  )
  ev <- new.env(parent = environment())
  ev$df <- df
  ev$.symtab <- symtab %||% list()
  eval(cl, envir = ev)
}

ds_form_read <- function(work, spec, symtab = NULL) {
  in_meta <- spec$in_meta
  ses <- sas_rt_active()
  if (!is.null(ses)) {
    for (i in spec$inputs) {
      m <- ses$meta[[i$name]]
      # a library member can be loaded when the step runs: fill metadata the
      # declaration did not have; a declaration's own metadata is kept, so
      # that an input that changed after it was declared is caught
      if (!is.null(m) && is.null(in_meta[[i$name]])) {
        in_meta[[i$name]] <- m
      }
    }
  }
  dfs <- lapply(spec$inputs, function(i) {
    m <- in_meta[[i$name]]
    has_opts <- !is.null(i$keep) || !is.null(i$drop) || !is.null(i$rename)
    plan_names <- NULL
    d <- if (has_opts && !is.null(m)) {
      plan <- ds_in_plan(m@names, i$opts, i$name, spec$line)
      plan_names <- plan$names
      sas_rt_ds(work, i$name, keep = plan$vars, rename = i$rename)
    } else if (has_opts) {
      abort_unsupported_construct(paste0(
        "reading ",
        toupper(i$name),
        " with data set options in the procedure form without its metadata"
      ))
    } else {
      sas_rt_ds(work, i$name)
    }
    if (!is.null(i$where)) {
      d <- ds_form_where(d, i$where, symtab)
    }
    if (!is.null(i$firstobs) || !is.null(i$obs)) {
      d <- sas_rt_obs_window(d, i$firstobs, i$obs)
    }
    expected <- if (has_opts) {
      plan_names
    } else if (is.null(m)) {
      NULL
    } else {
      m@names
    }
    if (!spec$translated && !is.null(m) && !identical(names(d), expected)) {
      abort_unsupported_construct(paste0(
        "the input ",
        toupper(i$name),
        " changed after the step was declared"
      ))
    }
    # (its read NOTE: sas_rt_ds())
    d
  })
  by <- spec$by
  iv <- vapply(spec$inputs, `[[`, "", "in_var")
  auto_in <- iv[!is.na(iv)]
  auto_flags <- character()
  auto_end <- character()
  if (spec$kind == "set") {
    df <- if (length(dfs) == 1L && all(is.na(iv))) {
      dfs[[1]]
    } else {
      sas_rt_set_input(
        dfs,
        in_vars = iv,
        by = if (length(by) && length(dfs) > 1L) by else NULL,
        descending = rep(FALSE, length(by))
      )
    }
    if (length(by)) {
      df <- sas_rt_check_sorted(df, by)
      # FIRST. and LAST. of the k-th BY variable from those of the one before
      # (a change of any of the first k keys), all columns added at once:
      # a call per prefix of the keys and a tibble [[<- per column took time
      # n^2 in the BY variables
      flags <- list()
      chg <- NULL
      for (k in seq_along(by)) {
        ck <- by_keys_change(df[[by[k]]])
        chg <- if (is.null(chg)) ck else chg | ck
        flags[[paste0("first.", by[k])]] <- as.numeric(chg)
        flags[[paste0("last.", by[k])]] <- as.numeric(c(chg[-1L], length(chg) > 0))[seq_along(chg)]
      }
      df[names(flags)] <- flags
      auto_flags <- paste0(c("first.", "last."), rep(by, each = 2L))
    }
    if (!is.null(spec$end)) {
      df[[spec$end]] <- as.numeric(seq_len(nrow(df)) == nrow(df))
      auto_end <- spec$end
    }
  } else {
    df <- sas_rt_merge_input(dfs, by = by, descending = rep(FALSE, length(by)), in_vars = iv)
    auto_flags <- paste0(c("first.", "last."), rep(by, each = 2L))
  }
  auto <- c(auto_in, auto_flags, auto_end)
  input_vars <- setdiff(names(df), auto)
  # a translated function reads the variables as WORK stores them (lower-case
  # names, no column attributes), as the program path's code does
  if (spec$translated) {
    disp <- stats::setNames(names(df), names(df))
    return(list(
      df = tibble::as_tibble(df),
      auto = auto,
      input_vars = input_vars,
      disp = disp,
      in_meta = in_meta
    ))
  }
  # numeric BY variables: `.` in one form (NA), so that a grouping by them in
  # the function (`.by =`) keeps one group per BY value as SAS compares them;
  # dplyr treats every NaN alike, so two kinds of special missing values in a
  # BY variable are not supported
  for (v in by) {
    if (is.numeric(df[[v]])) {
      code <- sas_miss_code(df[[v]])
      df[[v]][code %in% 1L] <- NA_real_
      if (length(unique(code[!is.na(code) & code != 1L])) > 1L) {
        abort_unsupported_construct(paste0(
          "two kinds of special missing values in the BY variable ",
          v,
          " in the procedure form"
        ))
      }
    }
  }
  # attributes and display names from the inputs' metadata (the first data
  # set with the variable)
  disp <- names(df)
  for (j in seq_along(df)) {
    v <- names(df)[j]
    x <- df[[j]]
    mi <- ds_form_in_meta(spec, v)
    if (!is.null(mi)) {
      k <- match(v, mi@names)
      disp[j] <- mi@disp[[k]] %||% v
      x <- col_attrs_set(
        x,
        list(
          label = mi@labels[[k]],
          format = mi@formats[[k]],
          informat = mi@informats[[k]],
          length = mi@lengths[[k]] %||% 8L,
          var = v
        )
      )
    }
    df[[j]] <- x
  }
  disp_of <- stats::setNames(disp, names(df))
  names(df) <- disp
  list(
    df = tibble::as_tibble(df),
    auto = auto,
    input_vars = input_vars,
    disp = disp_of,
    in_meta = in_meta
  )
}

# The metadata of the first input data set that has variable `v` (NULL: none).
ds_form_in_meta <- function(spec, v) {
  for (i in spec$inputs) {
    m <- spec$in_meta[[i$name]]
    if (!is.null(m) && v %in% m@names) {
      return(m)
    }
  }
  NULL
}

# DOW (`dow = TRUE`): the last row of each BY group of the input `df` (BY
# variables `by`), whose values the PDV holds when the loop ends.  The groups
# are dplyr::consecutive_id() of the sorted BY variables, a missing value
# keyed by its kind (.A is not .), as the LAST. flags.
ds_form_dow_rows <- function(df, by) {
  if (!nrow(df)) {
    return(df)
  }
  cols <- df[match(by, tolower(names(df)))]
  keys <- list()
  for (x in cols) {
    if (is.numeric(x)) {
      # one key per kind of missing value: `.` whatever its NA/NaN form
      code <- sas_miss_code(x)
      keys <- c(keys, list(ifelse(is.na(x), NA_real_, x), code))
    } else {
      keys <- c(keys, list(x))
    }
  }
  gid <- rlang::exec(dplyr::consecutive_id, !!!unname(keys))
  df[!duplicated(gid, fromLast = TRUE), , drop = FALSE]
}

# The rows a stage sees: in a DOW step the function's result (one row per BY
# group) over the last row of each group, so the variables the function does
# not compute keep the values of that row.
ds_ctx_fill <- function(x) {
  base <- ds_ctx_state$cur$dow
  if (is.null(base) || !is.data.frame(x)) {
    return(x)
  }
  x <- dplyr::ungroup(x)
  if (nrow(x) != nrow(base)) {
    ds_form_fail(
      "The function of a DOW step (`dow = TRUE`) gives ",
      nrow(x),
      " rows; the input has ",
      nrow(base),
      " BY groups (one row each, as `dplyr::summarise(.by = )` gives)."
    )
  }
  lb <- tolower(names(base))
  lx <- tolower(names(x))
  out <- base
  for (j in seq_along(x)) {
    k <- match(lx[j], lb)
    if (is.na(k)) {
      out[[names(x)[j]]] <- x[[j]]
      next
    }
    # a BY variable the function kept must hold the values of the groups
    if (lx[j] %in% tolower(ds_dow_by(base)) && !all(sas_eq(x[[j]], base[[k]]) == 1)) {
      ds_form_fail(
        "The rows of the DOW function are not the BY groups of the input, in their order (",
        names(x)[j],
        ")."
      )
    }
    out[[k]] <- x[[j]]
  }
  out
}

# The BY variables of the rows of a DOW step (the FIRST. variables).
ds_dow_by <- function(base) {
  sub("^first[.]", "", grep("^first[.]", names(base), value = TRUE))
}

# One output data set: list(data, meta).  The columns (automatic variables
# dropped, KEEP/DROP applied) in PDV order: with `.sas_src` the order of the
# analysis `m`, else the input variables in their order and then the new
# ones in the order the function made them.  Values typed and padded as
# stored in WORK; the attributes derived (ds_form_attr_derive()) and, with
# `.sas_src`, checked against the analysis.
ds_form_output <- function(o, m, rd, spec, nm) {
  fail <- function(what) ds_form_fail("WORK.", toupper(nm), ": ", what, ".")
  d <- o$data
  disp_new <- stats::setNames(names(d), tolower(names(d)))
  names(d) <- tolower(names(d))
  if (anyDuplicated(names(d))) {
    fail("two columns differ only in case")
  }
  # the automatic variables and the helper columns (names that start with a
  # dot: masks of IF conditions) never go out
  d <- d[setdiff(names(d), rd$auto)]
  d <- d[!startsWith(names(d), ".")]
  if (!is.null(o$keep)) {
    d <- d[intersect(names(d), tolower(o$keep))]
  }
  if (!is.null(o$drop)) {
    d <- d[setdiff(names(d), tolower(o$drop))]
  }
  # RENAME: `old_of` maps each output name to its name in the step (the
  # inputs' metadata, sas_attrs() and the statements' attributes use it)
  ren <- ds_form_rename(o$rename, names(d), fail)
  ren_disp <- attr(ren, "disp")
  if (!spec$src) {
    inp <- intersect(rd$input_vars, names(d))
    d <- d[c(inp, setdiff(names(d), inp))]
  }
  old_of <- stats::setNames(names(d), ren[names(d)])
  names(d) <- names(old_of)
  if (anyDuplicated(names(d))) {
    fail("RENAME gives two variables the same name")
  }
  if (spec$src) {
    if (is.null(m)) {
      fail("`.sas_src` gives no metadata")
    }
    extra <- setdiff(names(d), m@names)
    lack <- setdiff(m@names, names(d))
    if (length(extra) || length(lack)) {
      fail(paste0(
        "the columns differ from the variables of `.sas_src`",
        if (length(extra)) paste0(" (not in `.sas_src`: ", paste(extra, collapse = " "), ")"),
        if (length(lack)) paste0(" (missing: ", paste(lack, collapse = " "), ")")
      ))
    }
    vars <- m@names
  } else {
    vars <- names(d)
  }
  d <- d[vars]
  vars_old <- unname(old_of[vars])
  attrs <- o$attrs %||% structure(list(), class = "sasonr_attrs")
  unk <- setdiff(names(attrs), vars_old)
  if (length(unk)) {
    fail(paste0("sas_attrs() names variables that are not output: ", paste(unk, collapse = " ")))
  }
  out_m <- list(
    vars = vars,
    type = list(),
    len = list(),
    formats = list(),
    disp = list(),
    labels = list(),
    informats = list()
  )
  # the columns are replaced in the bare list (a tibble's `[[<-` checks the
  # whole data frame per column: time n^2 in the columns), the data frame's
  # attributes restored after the loop
  d_attrs <- attributes(d)
  d <- unclass(d)
  # per-variable values gathered once for all variables (one hashed match per
  # list, not a scan or a hash of it per variable), and the metadata of each
  # variable built in preallocated lists (a list grown by name is copied per
  # variable): time linear in the columns
  n <- length(vars)
  one <- function(v, x) if (is.null(x)) list() else stats::setNames(list(x), v)
  m_fields <- c("type", "len", "labels", "formats", "informats")
  m_at <- if (is.null(m)) {
    stats::setNames(vector("list", length(m_fields)), m_fields)
  } else {
    fields <- list(
      type = stats::setNames(as.list(m@types), m@names),
      len = stats::setNames(as.list(m@lengths), m@names),
      labels = stats::setNames(m@labels, m@names),
      formats = stats::setNames(m@formats, m@names),
      informats = stats::setNames(m@informats, m@names)
    )
    lapply(stats::setNames(m_fields, m_fields), function(f) list_lookup(fields[[f]], vars))
  }
  attrs_at <- list_lookup(unclass(attrs), vars_old)
  in_input <- vars_old %in% rd$input_vars
  disp_in <- list_lookup(as.list(rd$disp), vars_old)
  in_fields <- c("len", "labels", "formats", "informats")
  src <- rep(NA_integer_, n)
  in_at <- vector("list", length(spec$inputs))
  for (k in seq_along(spec$inputs)) {
    im <- spec$in_meta[[spec$inputs[[k]]$name]]
    if (!is.null(im)) {
      src[is.na(src) & in_input & vars_old %in% im@names] <- k
      if (any(src == k, na.rm = TRUE)) {
        im_fields <- list(
          len = stats::setNames(as.list(im@lengths), im@names),
          labels = stats::setNames(im@labels, im@names),
          formats = stats::setNames(im@formats, im@names),
          informats = stats::setNames(im@informats, im@names)
        )
        in_at[[k]] <- lapply(stats::setNames(in_fields, in_fields), function(f) {
          list_lookup(im_fields[[f]], vars_old)
        })
      }
    }
  }
  type_l <- len_l <- fmt_l <- inf_l <- lab_l <- disp_l <- vector("list", n)
  for (j in seq_along(vars)) {
    v <- vars[j]
    vo <- vars_old[j]
    m_v <- lapply(m_at, function(x) one(v, x[[j]]))
    mi_v <- if (!is.na(src[j])) lapply(in_at[[src[j]]], function(x) one(vo, x[[j]]))
    x <- d[[j]]
    attributes(x) <- NULL
    type <- if (is.character(x)) {
      "char"
    } else if (
      is.double(x) ||
        (is.logical(x) && all(is.na(x))) ||
        (spec$translated && (is.numeric(x) || is.logical(x)))
    ) {
      "num"
    }
    if (is.logical(x) && identical(type, "num")) {
      x <- as.numeric(x)
    }
    if (spec$src && !identical(type, m_v$type[[v]])) {
      fail(paste0(
        "column ",
        v,
        " is ",
        class(x)[1],
        "; `.sas_src` makes it ",
        if (m_v$type[[v]] == "char") "character" else "numeric (double)"
      ))
    }
    if (is.null(type)) {
      fail(paste0("column ", v, " is ", class(x)[1], "; a variable is character or double"))
    }
    a <- ds_form_attr_derive(v, type, attrs_at[[j]], rd, spec, m_v, fail, mi = mi_v, vo = vo)
    if (spec$src) {
      ds_form_attr_check(v, a, m_v, fail)
    }
    if (spec$translated) {
      # the translation stores its values as the program path does
      if (type == "num") {
        ds_form_num_out(x, vo, rd, spec)
      }
      x <- d[[j]]
    } else if (type == "char") {
      if (any(chr_bytes_set(x) > a$len, na.rm = TRUE)) {
        # a value is truncated at the assignment, before later statements use it
        abort_unsupported_construct(
          paste0("a value of ", v, " longer than its length ", a$len, " in the procedure form"),
          spec$line
        )
      }
      x <- sas_as_char(x, a$len)
    } else {
      x <- ds_form_num_out(x, vo, rd, spec, copies = o$copies %||% 1L)
    }
    d[[j]] <- x
    type_l[j] <- list(type)
    len_l[j] <- list(a$len)
    fmt_l[j] <- list(a$format)
    inf_l[j] <- list(a$informat)
    lab_l[j] <- list(a$label)
    disp_l[j] <- list(
      if (v != vo) {
        ren_disp[[v]]
      } else if (in_input[j]) {
        disp_in[[j]]
      } else {
        disp_new[[vo]]
      }
    )
  }
  # as assignments by name: an element set to NULL is left out
  named <- function(x) {
    if (!length(x)) list() else Filter(Negate(is.null), stats::setNames(x, vars))
  }
  out_m$type <- named(type_l)
  out_m$len <- named(len_l)
  out_m$formats <- named(fmt_l)
  out_m$informats <- named(inf_l)
  out_m$labels <- named(lab_l)
  out_m$disp <- named(disp_l)
  attributes(d) <- d_attrs
  list(data = tibble::as_tibble(d), meta = meta_descriptor(out_m))
}

# The new name of each output column `cols` (lower case, named by the old
# one; attribute `disp`: the new names as written) after RENAME `rename`
# (`c(new = "old")`).
ds_form_rename <- function(rename, cols, fail) {
  out <- stats::setNames(cols, cols)
  disp <- list()
  if (is.null(rename) || !length(rename)) {
    return(structure(out, disp = disp))
  }
  old <- tolower(unname(rename))
  new <- tolower(names(rename))
  unk <- setdiff(old, cols)
  if (length(unk)) {
    fail(paste0("RENAME names variables that are not output: ", paste(unk, collapse = " ")))
  }
  if (anyDuplicated(old)) {
    fail("RENAME renames a variable twice")
  }
  out[old] <- new
  disp[new] <- as.list(names(rename))
  structure(out, disp = disp)
}

# The attributes of output variable `v` (type `type`): list(len, label,
# format, informat; format and informat as parsed specifications).  The
# attributes the step's statements give come from `sas_attrs()` (`a`); the
# others from the first input data set with `v`, else for a new numeric
# variable length 8 and no format or label, for a new character variable the
# length of its first assignment (SAS's rule; the analysis of `.sas_src`
# gives it, a step without `.sas_src` gives it in `sas_attrs()`).
ds_form_attr_derive <- function(
  v,
  type,
  a,
  rd,
  spec,
  m,
  fail,
  vo = v,
  mi = if (vo %in% rd$input_vars) ds_form_in_meta(spec, vo)
) {
  given <- spec$stmt_attrs[[vo]] %||% character()
  unset <- structure(list(), class = "ds_form_unset")
  base <- if (!is.null(mi)) {
    list(
      len = mi$len[[vo]] %||% 8L,
      label = mi$labels[[vo]],
      format = mi$formats[[vo]],
      informat = mi$informats[[vo]]
    )
  } else if (type == "num") {
    list(len = 8L, label = NULL, format = NULL, informat = NULL)
  } else {
    list(
      len = if (spec$src && !"len" %in% given) m$len[[v]] else unset,
      label = NULL,
      format = NULL,
      informat = NULL
    )
  }
  for (f in given) {
    base[f] <- list(unset)
  }
  if (!is.null(a)) {
    if (!identical(a$type, type)) {
      fail(paste0(
        "sas_attrs() makes ",
        v,
        if (a$type == "char") " character" else " numeric",
        "; the column is ",
        if (type == "char") "character" else "numeric"
      ))
    }
    if (!is.null(a$len)) {
      base$len <- a$len
    }
    if (!is.null(a$label)) {
      base$label <- a$label
    }
    if (!is.null(a$format)) {
      base$format <- attr_fmt_spec(a$format, "format", v)
    }
    if (!is.null(a$informat)) base$informat <- attr_fmt_spec(a$informat, "informat", v)
  }
  for (f in names(base)) {
    if (!inherits(base[[f]], "ds_form_unset")) {
      next
    }
    if (f %in% given) {
      fail(paste0(
        "a statement of `.sas_src` gives the ",
        if (f == "len") "length" else f,
        " of ",
        v,
        "; write it in sas_attrs()"
      ))
    }
    fail(paste0(
      "the new character variable ",
      v,
      " needs its length in sas_attrs() (sas_char()): without `.sas_src` the first assignment that gives it is not known"
    ))
  }
  base
}

# The derived attributes `a` of `v` must equal the analysis `m` of `.sas_src`.
ds_form_attr_check <- function(v, a, m, fail) {
  got <- list(
    len = m$len[[v]] %||% 8L,
    label = m$labels[[v]],
    format = m$formats[[v]]$text,
    informat = m$informats[[v]]$text
  )
  want <- list(len = a$len, label = a$label, format = a$format$text, informat = a$informat$text)
  for (f in names(got)) {
    g <- got[[f]]
    w <- want[[f]]
    same <- if (f %in% c("format", "informat")) {
      identical(toupper(g %||% ""), toupper(w %||% ""))
    } else {
      identical(g, w)
    }
    if (!same) {
      fail(paste0(
        "variable ",
        v,
        ": the ",
        if (f == "len") "length" else f,
        " of `.sas_src` is ",
        if (is.null(g)) "none" else encodeString(as.character(g), quote = "'"),
        ", the step gives ",
        if (is.null(w)) "none" else encodeString(as.character(w), quote = "'")
      ))
    }
  }
  invisible()
}

# A numeric output column `x` of variable `v`, stored as the program path
# stores a computed value (sas_rt_num()):
#   - an infinite value is a mathematical operation that could not be
#     performed: missing, with its NOTE and a data error (with `.sas_src` the
#     step is re-run from its SAS text);
#   - a special missing value (.A-.Z, ._) that the inputs do not hold (more of
#     that kind than the input column has) may be the result of arithmetic,
#     which SAS makes `.`, or an assignment of the constant: with `.sas_src` the
#     SAS text decides (re-run), without it the step fails loud;
#   - with `.sas_src`, a missing value in a new variable may come with a
#     "Missing values were generated" NOTE that only the SAS text places
#     (re-run).
ds_form_num_out <- function(x, v, rd, spec, copies = 1L) {
  inf <- is.infinite(x)
  if (any(inf)) {
    if (spec$translated) {
      # the SAS text places the NOTE (re-run row by row)
      ds_form_needs_rerun()
      return(x)
    }
    note_math(NULL, sum(inf))
    x[inf] <- NA_real_
  }
  # a translated function makes its special missing values and NOTEs as the
  # program path does
  if (!anyNA(x) || spec$translated) {
    return(x)
  }
  code <- sas_miss_code(x)
  special <- code[!is.na(code) & code != 1L]
  if (length(special)) {
    have <- if (v %in% rd$input_vars) sas_miss_code(rd$df[[rd$disp[[v]]]]) else integer()
    made <- vapply(
      unique(special),
      # (a row written by `copies` OUTPUT calls holds its value that often)
      function(k) sum(special == k) > copies * sum(have %in% k),
      NA
    )
    if (any(made)) {
      # a function written by hand runs as written (never re-run from its SAS
      # text): whether its .A came from arithmetic (SAS makes it .) or from an
      # assignment (kept) is not known
      abort_unsupported_construct(
        paste0(
          "a special missing value computed in ",
          v,
          " in a step written by hand (arithmetic on .A gives ., an assignment keeps .A)"
        ),
        spec$line
      )
    }
  }
  x
}

# A data-masked expression evaluated on the rows of `x` as dplyr::mutate()
# evaluates it (n(), row_number() work), one value per row.
ds_eval_rows <- function(x, q) {
  if (!nrow(x)) {
    return(rlang::eval_tidy(q, data = x))
  }
  dplyr::mutate(dplyr::ungroup(x), .sasonr_v = !!q, .keep = "none")$.sasonr_v
}
