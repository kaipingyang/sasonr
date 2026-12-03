# The procedure form of the DATA step (spec 12 section 9, form B2; the
# decisions of section 15), not yet the translator's output.
#
#   s |> sas_data_step(
#     data = "want",
#     set = "have", by = grp,
#     \(df) df |> ... |> sas_data_output("want") |> sas_step(),
#     .sas_src = sas_src(16:27, "data want; ...")
#   )
#
# The arguments declare the inputs (`set` or `merge`, `by`, `end`, `dow`) and
# the outputs (`data`); the function computes the step on one data frame.
# The shell (ds_form_exec()) runs inside the program path: it reads the
# declared inputs (read NOTEs, FIRST./LAST., IN=, END=), calls the function
# under a step recorder (sas_step()), derives and checks the attributes of
# the outputs, puts their columns in PDV order and writes them to WORK.
#
# With `.sas_src` (translated code) the SAS text is parsed and analysed as in
# sas_run(): the declarations, the variables and their attributes must equal
# the analysis, and anything that needs a log place (a missing value
# generated, a data error) re-runs the step row by row from its SAS text (the
# engine's fallback, run.R), so the log follows the program path.
#
# Without `.sas_src` (a step written by hand) the shell runs a SAS text made
# of the declarations only (DATA, SET or MERGE, BY) with no source echo; the
# merged messages are written without places (log_program_placeless()), the
# data-error NOTEs without line and column; the lines that follow a data
# error, which only a row-by-row run gives (the values of the variables), are
# replaced by an R warning of class `sasonr_data_error`.  Values never depend on the log.
#
# Supported: one SET or one MERGE statement (at the top of the step, or the
# SET/BY of a DOW loop), data set options IN= only, BY without DESCENDING,
# END= on SET, implicit or routed output with sas_data_output(), CALL
# SYMPUTX/SYMPUT with sas_symputx()/sas_symput().  Everything else fails loud.

# ---- the step recorder (section 9.2) ------------------------------------------

# The current recorder (dplyr's context.R pattern): set by sas_step() for the
# evaluation of its argument, read by the stages.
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
      c(
        paste0("`", what, "()` must be called inside `sas_step()`."),
        i = "End the pipe of the step with `|> sas_step()`; a stage evaluated before it would lose its record."
      ),
      class = c("sasonr_error_outside_step", "sasonr_error")
    )
  }
  rec
}

ds_form_fail <- function(...) {
  rlang::abort(paste0(...), class = c("sasonr_form_mismatch", "sasonr_error"))
}

#' Stages of a DATA step in its procedure form
#'
#' The procedure form of the DATA step (`sas_data_step()` with `set` or
#' `merge`) is being designed. `sas_step()` ends the pipe of the step's
#' function and collects what its stages recorded: the output data sets
#' ([sas_data_output()]) and the macro variables (`sas_symputx()`,
#' `sas_symput()`). The stages fail outside `sas_step()`.
#'
#' `sas_if()` evaluates `then` only on the rows where `cond` is true (SAS
#' truth: not missing and not 0) and `else` only on the other rows, as an
#' IF/THEN/ELSE statement executes one branch.
#'
#' `sas_attrs()` gives the attributes that LENGTH, FORMAT, INFORMAT, LABEL
#' and ATTRIB statements give to output variables (`sas_char()`,
#' `sas_num()`); the other attributes come from the input data sets, or for a
#' new variable from its first assignment (numeric: length 8). With
#' `.sas_src` they must equal the attributes of the SAS text, or the step
#' fails. Without it, a new character variable needs its length here.
#'
#' `sas_rt_sum_acc()` is the value of `t = sum(t, x)` after the rows of `x`,
#' `t` starting missing (a sum in row order, one addition per row).
#' @param x The data frame of the step (a stage), or the pipe (`sas_step()`).
#' @param ... `sas_symputx()`, `sas_symput()`: `name = value`, the value
#'   evaluated on the rows of `x`. `sas_attrs()`: `variable = sas_char()` or
#'   `sas_num()`.
#' @param .when Rows on which the stage executes (a condition evaluated on the
#'   rows of `x`); `NULL`: every row.
#' @param cond,then,else The condition and the two branches of `sas_if()`.
#' @param length,label,format,informat Variable attributes (`NULL`: not given
#'   by a statement).
#' @return `sas_step()`: the result of the step (class `sasonr_ds_result`).
#'   The stages: `x`, unchanged.
#' @keywords internal
#' @name sas_step_stages
NULL

#' @rdname sas_step_stages
#' @export
sas_step <- function(x) {
  if (!is.null(ds_rec_state$cur)) {
    abort_unsupported_construct("a `sas_step()` inside another `sas_step()`")
  }
  rec <- new.env(parent = emptyenv())
  rec$outputs <- list()
  rec$symput <- list()
  old <- ds_rec_poke(rec)
  on.exit(ds_rec_poke(old), add = TRUE, after = FALSE)
  # the pipe runs now, with the recorder in place
  force(x)
  structure(
    list(outputs = rec$outputs, symput = rec$symput),
    class = "sasonr_ds_result"
  )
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
    w <- sas_rt_true(w)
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

#' @rdname sas_step_stages
#' @export
sas_symputx <- function(x, ..., .when = NULL) {
  ds_symput_stage(x, rlang::enquos(...), rlang::enquo(.when), TRUE, "sas_symputx")
}

#' @rdname sas_step_stages
#' @export
sas_symput <- function(x, ..., .when = NULL) {
  ds_symput_stage(x, rlang::enquos(...), rlang::enquo(.when), FALSE, "sas_symput")
}

#' Write rows to an output data set of a DATA step
#'
#' `sas_data_output()` is the OUTPUT statement of a DATA step written in its
#' procedure form: `sas_data_step()` with `set` or `merge` and a function of
#' one data frame (the form is being designed; its other stages are internal
#' for now). The rows of `x` go to the output data set `name`.
#'
#' * Without `.when` every row goes out. This is the implicit output at the
#'   end of each iteration of a step without an OUTPUT statement.
#' * With `.when` only the rows where the condition holds go out, as an
#'   `OUTPUT` statement after an `IF`.
#' * Call it once for each data set the step writes.
#'
#' The step decides the order of the columns: the variables of the input
#' data sets first, in their order, then the new variables (the order of the
#' program data vector). Character values reach the function with their
#' trailing blanks, as SAS stores them; compare them with [sas_eq()].
#' Variables that the step creates take their attributes from `attrs` (the
#' LENGTH, FORMAT, INFORMAT, LABEL and ATTRIB statements), variables of the
#' input data sets keep theirs.
#'
#' @param x The data frame of the step, in the pipe of the step's function.
#' @param name The output data set (one of `data` of `sas_data_step()`).
#' @param keep,drop Variables to keep or to drop (character vectors), as the
#'   KEEP and DROP statements.
#' @param attrs Attributes of output variables, `sas_attrs()`.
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
#'         dplyr::mutate(flag = sas_if(sas_rt_gt(aval, 7), 1, 0)) |>
#'         sas_data_output("high", .when = flag == 1) |>
#'         sas_data_output("all", drop = "flag") |>
#'         sas_step()
#'     }
#'   )
#' # the rows with AVAL above 7
#' sas_work(s)$high$id
#' # 2 3
#' @export
sas_data_output <- function(x, name, keep = NULL, drop = NULL, attrs = NULL, .when = NULL) {
  when <- rlang::enquo(.when)
  force(x)
  rec <- ds_rec_peek("sas_data_output")
  if (!is.data.frame(x)) {
    rlang::abort("`sas_data_output()` takes the data frame of the step.", class = "sasonr_error")
  }
  if (!rlang::is_string(name)) {
    rlang::abort(
      "`name` of `sas_data_output()` must be one data set name.",
      class = "sasonr_error"
    )
  }
  for (a in list(keep, drop)) {
    if (!is.null(a) && !is.character(a)) {
      rlang::abort(
        "`keep` and `drop` of `sas_data_output()` take variable names as strings.",
        class = "sasonr_error"
      )
    }
  }
  if (!is.null(attrs) && !inherits(attrs, "sasonr_attrs")) {
    rlang::abort("`attrs` of `sas_data_output()` takes `sas_attrs()`.", class = "sasonr_error")
  }
  nm <- tolower(name)
  if (!is.null(rec$outputs[[nm]])) {
    abort_unsupported_construct(paste0("two sas_data_output() stages for ", toupper(nm)))
  }
  xo <- ds_ctx_fill(x)
  rows <- ds_when_rows(xo, when)
  rec$outputs[[nm]] <- list(
    data = xo[rows, , drop = FALSE],
    keep = keep,
    drop = drop,
    attrs = attrs
  )
  x
}

# The rows a sas_if() branch is evaluated on (for a sas_if() nested in it).
sas_if_state <- new.env(parent = emptyenv())
sas_if_state$data <- NULL

#' @rdname sas_step_stages
#' @export
sas_if <- function(cond, then, `else` = NA) {
  c0 <- cond
  n <- length(c0)
  yes <- if (is.logical(c0)) c0 %in% TRUE else sas_rt_true(c0)
  q_then <- rlang::enquo(then)
  q_else <- rlang::enquo(`else`)
  # the current data of the verb (columns made earlier in the same call too);
  # inside a branch of an outer sas_if(), the rows of that branch
  data <- sas_if_state$data %||% dplyr::pick(dplyr::everything())
  if (nrow(data) != n) {
    abort_unsupported_construct("sas_if() with a condition that is not one value per row")
  }
  branch <- function(q, rows) {
    if (!length(rows)) {
      return(NULL)
    }
    sub <- data[rows, , drop = FALSE]
    old <- sas_if_state$data
    sas_if_state$data <- sub
    on.exit(sas_if_state$data <- old, add = TRUE)
    v <- rlang::eval_tidy(q, data = sub)
    if (length(v) != 1L && length(v) != length(rows)) {
      abort_unsupported_construct("a sas_if() branch that is not one value per row")
    }
    rep_len(v, length(rows))
  }
  a <- branch(q_then, which(yes))
  b <- branch(q_else, which(!yes))
  # a logical NA branch is the missing value of the other branch's type
  if (is.logical(a) && all(is.na(a))) {
    a <- if (is.character(b)) rep(NA_character_, length(a)) else as.numeric(a)
  }
  if (is.logical(b) && all(is.na(b))) {
    b <- if (is.character(a)) rep(NA_character_, length(b)) else as.numeric(b)
  }
  out <- vctrs::vec_init(vctrs::vec_ptype_common(a, b), n)
  if (length(a)) {
    out[yes] <- a
  }
  if (length(b)) {
    out[!yes] <- b
  }
  out
}

#' @rdname sas_step_stages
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
  if (!all(vapply(a, inherits, NA, "sasonr_var_attr"))) {
    rlang::abort("`sas_attrs()` takes `sas_char()` or `sas_num()` values.", class = "sasonr_error")
  }
  names(a) <- tolower(nm)
  structure(a, class = "sasonr_attrs")
}

#' @rdname sas_step_stages
#' @export
sas_char <- function(length = NULL, label = NULL, format = NULL, informat = NULL) {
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
  new_ds_var_attr("char", length, label, format, informat)
}

#' @rdname sas_step_stages
#' @export
sas_num <- function(label = NULL, format = NULL, informat = NULL, length = NULL) {
  if (
    !is.null(length) &&
      (!is.numeric(length) || length(length) != 1L || is.na(length) || length < 3 || length > 8)
  ) {
    rlang::abort("`length` of `sas_num()` must be a number from 3 to 8.", class = "sasonr_error")
  }
  new_ds_var_attr("num", length, label, format, informat)
}

new_ds_var_attr <- function(type, len, label, format, informat) {
  structure(
    list(
      type = type,
      len = if (!is.null(len)) as.integer(len),
      label = label,
      format = format,
      informat = informat
    ),
    class = "sasonr_var_attr"
  )
}

#' Compare values as SAS compares them
#'
#' `sas_eq(x, y)` is the `=` comparison of SAS for use in R code, such as the
#' function of a DATA step in its procedure form ([sas_data_output()]):
#'
#' * Character values are compared without their trailing blanks, so
#'   `"AB  "` equals `"AB"`. A character variable holds its value padded
#'   with blanks to its length.
#' * A missing value equals a missing value of the same kind: `.` equals
#'   `.`, `.A` equals `.A`, and `.A` does not equal `.`.
#' * The result is never missing: `TRUE` or `FALSE` on each row.
#'
#' In the function of a DATA step, character values keep the blanks that pad
#' them to their length, so `x == "AB"` is `FALSE` for the value `"AB  "`:
#' use `sas_eq(x, "AB")`.
#'
#' A character value compared with a numeric value fails (in a SAS program
#' one of them is converted, with a NOTE; write the conversion in R).
#'
#' @param x,y Two character vectors or two numeric vectors; a value of
#'   length 1 is recycled.
#' @return A logical vector.
#' @examples
#' # trailing blanks do not count
#' sas_eq("AB  ", "AB")
#' # TRUE
#' # a missing value equals a missing value of the same kind
#' sas_eq(c(NA, 1), NA)
#' # TRUE FALSE
#' sas_eq(sas_missing(".A"), NA)
#' # FALSE
#' @export
sas_eq <- function(x, y) {
  # NA (logical) is the missing value
  na_num <- function(v) if (is.logical(v) && all(is.na(v))) as.numeric(v) else v
  x <- na_num(x)
  y <- na_num(y)
  if (!(is.character(x) || is.numeric(x)) || !(is.character(y) || is.numeric(y))) {
    rlang::abort("`sas_eq()` compares character or numeric vectors.", class = "sasonr_error")
  }
  sas_cmp(x, y) == 0L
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
#'
#' For a total per BY group, as `if first.grp then total = 0;` before the
#' sum statement, call it inside `dplyr::mutate(.by = grp)`.
#'
#' @param x A numeric vector: the values added, in row order.
#' @param init The value of the accumulator before the first row (a number,
#'   not missing).
#' @return A numeric vector as long as `x`.
#' @examples
#' # a missing value adds 0
#' sas_cumsum(c(1, NA, 2))
#' # 1 1 3
#' # RETAIN total 10;
#' sas_cumsum(c(1, 2), init = 10)
#' # 11 13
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
  sas_rt_cumsum(x, init, length(x))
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
  spec <- ds_form_spec(session, data, fn, .sas_src, set, merge, by, end, dow)
  code <- list(rlang::call2(ds_form_exec, quote(work), quote(.symtab), spec))
  if (spec$src) {
    list(text = .sas_src$text, line = .sas_src$lines[1], code = code, echo = TRUE)
  } else {
    list(text = ds_form_skeleton(spec), line = 1L, code = code, echo = FALSE)
  }
}

# The declarations of a step checked (against `.sas_src` when given): the
# specification the shell runs (ds_form_exec()).
ds_form_spec <- function(session, data, fn, .sas_src, set, merge, by, end, dow) {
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
  if (kind == "set" && length(inputs) != 1L) {
    abort_unsupported_construct("a SET statement with several data sets in the procedure form")
  }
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
  src <- !is.null(.sas_src)
  step <- if (src) ds_form_check_src(.sas_src, data, kind, inputs, by, end, dow)
  names_in <- vapply(inputs, `[[`, "", "name")
  missing_in <- names_in[!names_in %in% ls(session$work)]
  if (length(missing_in)) {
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
    line = step$line,
    # the attributes the step's statements give (sas_attrs() lists them)
    stmt_attrs = if (src) ds_form_stmt_attrs(step$stmts),
    # what the declarations assume about the inputs (their metadata now)
    in_meta = session$meta[names_in]
  )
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
  lapply(st$datasets, function(d) {
    other <- setdiff(names(d$options), "in_var")
    if (length(other)) {
      abort_unsupported_construct(paste0(
        "the data set option ",
        toupper(sub("_var$", "", other[1])),
        "= in the procedure form"
      ))
    }
    if (grepl(".", d$name, fixed = TRUE) && !startsWith(tolower(d$name), "work.")) {
      abort_unsupported_construct("a data set of another library in the procedure form")
    }
    list(
      name = sub("^work[.]", "", tolower(d$name)),
      in_var = tolower(d$options$in_var %||% NA_character_)
    )
  })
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
  step <- p$steps[[1]]
  fail <- function(what) {
    ds_form_fail("The arguments of `sas_data_step()` do not match `.sas_src`: ", what, ".")
  }
  outs <- if (isTRUE(step$null)) character() else tolower(vapply(step$outputs, `[[`, "", "name"))
  if (any(vapply(step$outputs, function(o) length(o$options) > 0L, NA))) {
    abort_unsupported_construct("data set options on the DATA statement in the procedure form")
  }
  if (!setequal(outs, setdiff(tolower(data), "_null_"))) {
    fail(paste0(
      "DATA names ",
      if (length(outs)) toupper(paste(outs, collapse = " ")) else "_NULL_"
    ))
  }
  # the reader statements, at the top or in the DO loop of a DOW
  top <- step$stmts
  readers <- Filter(function(s) s$stmt %in% c("set", "merge", "update", "modify"), top)
  bys <- Filter(function(s) s$stmt == "by", top)
  n_dow <- 0L
  for (s in top) {
    if (identical(s$stmt, "do") && ds_form_is_dow(s)) {
      n_dow <- n_dow + 1L
      readers <- c(readers, Filter(function(b) b$stmt %in% c("set", "merge"), s$body))
      bys <- c(bys, Filter(function(b) b$stmt == "by", s$body))
    }
  }
  nested <- ds_form_count_readers(top) - length(readers)
  if (length(readers) != 1L || nested > 0L) {
    abort_unsupported_construct(
      "a DATA step with several reader statements, or reading inside conditions, in the procedure form",
      step$line
    )
  }
  if (!identical(n_dow > 0L, dow)) {
    fail(
      if (dow) {
        "`dow = TRUE` but the step has no DO UNTIL (LAST.x) loop around SET and BY"
      } else {
        "the step reads in a DO UNTIL (LAST.x) loop (`dow = TRUE`)"
      }
    )
  }
  r <- readers[[1]]
  if (r$stmt != kind) {
    fail(paste0("the step has a ", toupper(r$stmt), " statement"))
  }
  if (!is.null(r$nobs) || !is.null(r$point) || !is.null(r$updatemode)) {
    abort_unsupported_construct("NOBS=, POINT= or UPDATEMODE= in the procedure form", step$line)
  }
  got <- lapply(r$datasets, function(d) {
    list(
      name = sub("^work[.]", "", tolower(d$name)),
      in_var = tolower(d$options$in_var %||% NA_character_)
    )
  })
  if (!identical(got, inputs)) {
    fail(paste0(
      toupper(kind),
      " reads ",
      paste(vapply(r$datasets, `[[`, "", "name"), collapse = " "),
      " with other data sets or IN= variables"
    ))
  }
  if (!identical(tolower(r$end %||% NA_character_), tolower(end %||% NA_character_))) {
    fail("END= differs")
  }
  sby <- if (length(bys)) bys[[1]] else NULL
  if (length(bys) > 1L) {
    abort_unsupported_construct("several BY statements in the procedure form", step$line)
  }
  if (!identical(tolower(sby$vars %||% character()), by)) {
    fail("BY differs")
  }
  if (any(sby$descending %||% FALSE)) {
    abort_unsupported_construct("BY DESCENDING in the procedure form", step$line)
  }
  step
}

# DO UNTIL (LAST.x) whose body starts with SET and BY, x the last BY
# variable: a DOW loop (the reading is the shell's, the group summary the
# function's).  DO WHILE (NOT LAST.x) is not one: LAST.x starts at 1, so the
# loop does not run in the first iteration (the step then loops), and it
# fails loud as any other reading in a DO loop.
ds_form_is_dow <- function(s) {
  if (!identical(s$kind, "until") || length(s$body) < 2L) {
    return(FALSE)
  }
  b1 <- s$body[[1]]
  b2 <- s$body[[2]]
  if (!identical(b1$stmt, "set") || !identical(b2$stmt, "by") || !length(b2$vars)) {
    return(FALSE)
  }
  cond <- s$cond
  identical(cond$node, "var") &&
    identical(tolower(cond$name), paste0("last.", tolower(b2$vars[length(b2$vars)])))
}

# Call `f` on every statement of a statement list, nested ones too.
ds_form_walk <- function(stmts, f) {
  for (s in stmts) {
    if (!is.list(s)) {
      next
    }
    if (!is.null(s$stmt)) {
      f(s)
    }
    for (k in c("body", "then", "else", "stmts", "whens", "otherwise")) {
      sub <- s[[k]]
      if (is.list(sub) && length(sub)) {
        if (!is.null(sub$stmt)) {
          sub <- list(sub)
        }
        ds_form_walk(sub, f)
      }
    }
  }
  invisible()
}

# All reader statements of a statement list (nested ones too).
ds_form_count_readers <- function(stmts) {
  n <- 0L
  ds_form_walk(stmts, function(s) {
    if (isTRUE(s$stmt %in% c("set", "merge", "update", "modify"))) {
      n <<- n + 1L
    }
  })
  n
}

# The attributes that statements give (LENGTH, FORMAT, INFORMAT, LABEL,
# ATTRIB, anywhere in the step: they take effect at compile time): a list
# variable -> fields ("len", "label", "format", "informat").  Variable lists
# other than names and numbered ranges are left out (their attributes are
# still checked against the analysis).
ds_form_stmt_attrs <- function(stmts) {
  out <- list()
  add <- function(items, fields) {
    for (it in items) {
      vs <- switch(
        it$kind %||% "",
        name = tolower(it$name),
        range = tolower(expand_numbered_range(it$from, it$to)),
        character()
      )
      for (v in vs) {
        out[[v]] <<- union(out[[v]], fields)
      }
    }
  }
  ds_form_walk(stmts, function(s) {
    switch(
      s$stmt,
      length = for (sp in s$specs) {
        add(sp$vars, "len")
      },
      format = for (sp in s$specs) {
        if (!is.null(sp$fmt)) add(sp$vars, "format")
      },
      informat = for (sp in s$specs) {
        if (!is.null(sp$fmt)) add(sp$vars, "informat")
      },
      label = for (v in names(s$labels)) {
        add(list(list(kind = "name", name = v)), "label")
      },
      attrib = for (g in s$groups) {
        add(
          g$vars,
          c(
            if (!is.null(g$len)) "len",
            if (!is.null(g$label)) "label",
            if (!is.null(g$format)) "format",
            if (!is.null(g$informat)) "informat"
          )
        )
      },
      NULL
    )
  })
  out
}

# The shell at run time (the code of the step in the program path): read the
# inputs, call the function, check and write the outputs, set the macro
# variables.  `work`, `symtab`: the step's WORK and macro symbol table.
ds_form_exec <- function(work, symtab, spec) {
  ds_ctx_state$check <- NULL
  rd <- ds_form_read(work, spec)
  ds_form_check_eq(spec$fn, rd$df)
  old <- ds_ctx_state$cur
  ds_ctx_state$cur <- if (spec$dow) list(dow = ds_form_dow_rows(rd$df, spec$by))
  on.exit(ds_ctx_state$cur <- old, add = TRUE)
  res <- spec$fn(rd$df)
  ds_ctx_state$cur <- old
  if (!inherits(res, "sasonr_ds_result")) {
    ds_form_fail("The function of the DATA step must end with `sas_step()`.")
  }
  if (!setequal(names(res$outputs), spec$data)) {
    ds_form_fail(
      "The sas_data_output() stages (",
      paste(toupper(names(res$outputs)), collapse = ", "),
      ") are not the data sets of `data` (",
      paste(toupper(spec$data), collapse = ", "),
      ")."
    )
  }
  ses <- sas_rt_active()
  outs <- list()
  for (nm in spec$data) {
    outs[[nm]] <- ds_form_output(res$outputs[[nm]], ses$meta[[nm]], rd, spec, nm)
  }
  rt <- rt_diag()
  if (spec$src) {
    if (isTRUE(rt$err) || isTRUE(rt$mv_rerun) || length(rt$places) || length(rt$notes)) {
      # a result the form cannot log with its places: the engine re-runs the
      # step row by row from its SAS text
      rt$mv_rerun <- TRUE
      if (isTRUE(getOption("sasonr.check_form", FALSE))) {
        ds_ctx_state$check <- list(session = ses, data = lapply(outs, `[[`, "data"))
      }
      return(invisible())
    }
  } else {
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
        "A data error in a DATA step without `.sas_src`.",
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
      if (is.numeric(a) && isTRUE((m$len[[v]] %||% 8L) < 8L)) {
        a <- sas_num_store(a, m$len[[v]])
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
ds_form_read <- function(work, spec) {
  dfs <- lapply(spec$inputs, function(i) {
    d <- sas_rt_ds(work, i$name)
    m <- spec$in_meta[[i$name]]
    if (!is.null(m) && !identical(names(d), m$vars)) {
      abort_unsupported_construct(paste0(
        "the input ",
        toupper(i$name),
        " changed after the step was declared"
      ))
    }
    sas_rt_note_read(d, i$name)
  })
  by <- spec$by
  auto <- character()
  if (spec$kind == "set") {
    df <- dfs[[1]]
    if (length(by)) {
      df <- sas_rt_check_sorted(df, by)
      for (k in seq_along(by)) {
        keys <- unname(as.list(df[by[seq_len(k)]]))
        df[[paste0("first.", by[k])]] <- rlang::exec(sas_rt_first, !!!keys)
        df[[paste0("last.", by[k])]] <- rlang::exec(sas_rt_last, !!!keys)
      }
      auto <- c(auto, paste0(c("first.", "last."), rep(by, each = 2L)))
    }
    if (!is.null(spec$end)) {
      df[[spec$end]] <- as.numeric(seq_len(nrow(df)) == nrow(df))
      auto <- c(auto, spec$end)
    }
  } else {
    iv <- vapply(spec$inputs, `[[`, "", "in_var")
    df <- sas_rt_merge_input(dfs, by = by, descending = rep(FALSE, length(by)), in_vars = iv)
    auto <- c(auto, iv[!is.na(iv)], paste0(c("first.", "last."), rep(by, each = 2L)))
  }
  input_vars <- setdiff(names(df), auto)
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
      disp[j] <- mi$disp[[v]] %||% v
      x <- col_attrs_set(
        x,
        list(
          label = mi$labels[[v]],
          format = mi$formats[[v]],
          informat = mi$informats[[v]],
          length = mi$len[[v]] %||% 8L,
          var = v
        )
      )
    }
    df[[j]] <- x
  }
  disp_of <- stats::setNames(disp, names(df))
  names(df) <- disp
  list(df = tibble::as_tibble(df), auto = auto, input_vars = input_vars, disp = disp_of)
}

# The metadata of the first input data set that has variable `v` (NULL: none).
ds_form_in_meta <- function(spec, v) {
  for (i in spec$inputs) {
    m <- spec$in_meta[[i$name]]
    if (!is.null(m) && v %in% m$vars) {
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
    if (lx[j] %in% tolower(ds_dow_by(base)) && !all(sas_eq(x[[j]], base[[k]]))) {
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
  d <- d[setdiff(names(d), rd$auto)]
  if (!is.null(o$keep)) {
    d <- d[intersect(names(d), tolower(o$keep))]
  }
  if (!is.null(o$drop)) {
    d <- d[setdiff(names(d), tolower(o$drop))]
  }
  if (spec$src) {
    if (is.null(m)) {
      fail("`.sas_src` gives no metadata")
    }
    extra <- setdiff(names(d), m$vars)
    lack <- setdiff(m$vars, names(d))
    if (length(extra) || length(lack)) {
      fail(paste0(
        "the columns differ from the variables of `.sas_src`",
        if (length(extra)) paste0(" (not in `.sas_src`: ", paste(extra, collapse = " "), ")"),
        if (length(lack)) paste0(" (missing: ", paste(lack, collapse = " "), ")")
      ))
    }
    vars <- m$vars
  } else {
    inp <- intersect(rd$input_vars, names(d))
    vars <- c(inp, setdiff(names(d), inp))
  }
  d <- d[vars]
  attrs <- o$attrs %||% structure(list(), class = "sasonr_attrs")
  unk <- setdiff(names(attrs), vars)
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
  for (v in vars) {
    x <- d[[v]]
    attributes(x) <- NULL
    type <- if (is.character(x)) {
      "char"
    } else if (is.double(x) || (is.logical(x) && all(is.na(x)))) {
      "num"
    }
    if (is.logical(x) && identical(type, "num")) {
      x <- as.numeric(x)
    }
    if (spec$src && !identical(type, m$type[[v]])) {
      fail(paste0(
        "column ",
        v,
        " is ",
        class(x)[1],
        "; `.sas_src` makes it ",
        if (m$type[[v]] == "char") "character" else "numeric (double)"
      ))
    }
    if (is.null(type)) {
      fail(paste0("column ", v, " is ", class(x)[1], "; a variable is character or double"))
    }
    a <- ds_form_attr_derive(v, type, attrs[[v]], rd, spec, m, fail)
    if (spec$src) {
      ds_form_attr_check(v, a, m, fail)
    }
    if (type == "char") {
      if (any(chr_bytes(x) > a$len, na.rm = TRUE)) {
        # a value is truncated at the assignment, before later statements use it
        abort_unsupported_construct(
          paste0("a value of ", v, " longer than its length ", a$len, " in the procedure form"),
          spec$line
        )
      }
      x <- sas_rt_char(x, a$len)
    } else {
      x <- ds_form_num_out(x, v, rd, spec)
    }
    d[[v]] <- x
    out_m$type[[v]] <- type
    out_m$len[[v]] <- a$len
    out_m$formats[v] <- list(a$format)
    out_m$informats[v] <- list(a$informat)
    out_m$labels[v] <- list(a$label)
    out_m$disp[[v]] <- if (v %in% rd$input_vars) rd$disp[[v]] else disp_new[[v]]
  }
  out_m$formats <- Filter(Negate(is.null), out_m$formats)
  out_m$informats <- Filter(Negate(is.null), out_m$informats)
  out_m$labels <- Filter(Negate(is.null), out_m$labels)
  list(data = tibble::as_tibble(d), meta = out_m)
}

# The attributes of output variable `v` (type `type`): list(len, label,
# format, informat; format and informat as parsed specifications).  The
# attributes the step's statements give come from `sas_attrs()` (`a`); the
# others from the first input data set with `v`, else for a new numeric
# variable length 8 and no format or label, for a new character variable the
# length of its first assignment (SAS's rule; the analysis of `.sas_src`
# gives it, a step without `.sas_src` gives it in `sas_attrs()`).
ds_form_attr_derive <- function(v, type, a, rd, spec, m, fail) {
  given <- spec$stmt_attrs[[v]] %||% character()
  mi <- if (v %in% rd$input_vars) ds_form_in_meta(spec, v)
  unset <- structure(list(), class = "ds_form_unset")
  base <- if (!is.null(mi)) {
    list(
      len = mi$len[[v]] %||% 8L,
      label = mi$labels[[v]],
      format = mi$formats[[v]],
      informat = mi$informats[[v]]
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
ds_form_num_out <- function(x, v, rd, spec) {
  inf <- is.infinite(x)
  if (any(inf)) {
    note_math(NULL, sum(inf))
    x[inf] <- NA_real_
  }
  if (!anyNA(x)) {
    return(x)
  }
  code <- sas_miss_code(x)
  special <- code[!is.na(code) & code != 1L]
  if (length(special)) {
    have <- if (v %in% rd$input_vars) sas_miss_code(rd$df[[rd$disp[[v]]]]) else integer()
    made <- vapply(
      unique(special),
      function(k) sum(special == k) > sum(have %in% k),
      NA
    )
    if (any(made)) {
      if (!spec$src) {
        abort_unsupported_construct(
          paste0(
            "a special missing value computed in ",
            v,
            " in a step without `.sas_src` (arithmetic on .A gives ., an assignment keeps .A;",
            " only `.sas_src` tells which)"
          ),
          spec$line
        )
      }
      ds_form_needs_rerun()
    }
  }
  if (spec$src && !(v %in% rd$input_vars)) {
    ds_form_needs_rerun()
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
