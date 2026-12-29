# IF-THEN/ELSE and SELECT groups on the rows where each branch runs ---------

#' IF-THEN/ELSE and SELECT groups that run each branch only on its rows
#'
#' `sas_if_else()` and `sas_select()` assign a value as an IF-THEN/ELSE
#' statement and a SELECT group of a DATA step assign it. Call them inside
#' [dplyr::mutate()], or with vectors of one length.
#'
#' | SAS statements | R call |
#' |---|---|
#' | `if c1 then x = v1; else if c2 then x = v2; else x = v;` | `x = sas_if_else(c1 ~ v1, c2 ~ v2, .else = v)` |
#' | `if c1 then x = v1;` | `x = sas_if_else(c1 ~ v1, .else = x)` |
#' | `select; when (c1) x = v1; otherwise x = v; end;` | `x = sas_select(c1 ~ v1, .otherwise = v)` |
#' | `select (e); when (1) x = v1; when (2, 3) x = v2; otherwise x = v; end;` | `x = sas_select(.x = e, 1 ~ v1, c(2, 3) ~ v2, .otherwise = v)` |
#' | `if c then do; a = 1; b = a + 1; end;` | `sas_if_else(c ~ tibble::tibble(a = 1, b = a + 1), .else = tibble::tibble(a = a, b = b))` |
#'
#' How the rows are taken:
#'
#' * The branches are taken in order. A condition is evaluated only on the
#'   rows that no earlier branch took. Its truth is the SAS truth of
#'   [sas_true()]: a missing value and 0 are false (a logical `NA` too).
#' * A value is evaluated only on the rows of its branch. A value that would
#'   raise a NOTE or a data error on the other rows raises none there, as in
#'   a DATA step that runs row by row.
#' * In the value form of `sas_select()`, `.x` is the SELECT expression,
#'   evaluated once per row. The left side of each branch is a WHEN value,
#'   or several of them in `c()` or `list()`. A row takes the first branch
#'   with a value equal to its SELECT value under the SAS comparison rules of
#'   [sas_eq()]: character values are compared after padding the shorter one
#'   with blanks, and a missing value equals only the same kind of missing
#'   value (`.` is not `.A`). Without `.x` the left sides are conditions.
#'
#' The value form is shaped like [dplyr::case_match()] (`.x`, then
#' `values ~ value`), with these differences: the values are compared by the
#' comparison rules above (not by `vctrs::vec_in()`), each value of a branch is
#' evaluated only on the rows that no earlier value matched, and
#' `.otherwise` takes the place of `.default` (without it a row that no
#' branch takes is an error, not missing).
#'
#' Rows that no branch takes:
#'
#' * `sas_if_else()`: they take `.else`. For an IF statement without ELSE
#'   give the variable itself, `x = sas_if_else(c ~ v, .else = x)`: the
#'   rows keep its current value. Without `.else` such rows are an error
#'   (the helper does not guess which variable the call assigns).
#' * `sas_select()` without `.otherwise`: an error of class
#'   `sasonr_select_unmatched`, the error of a SELECT group in which no WHEN
#'   clause matches and no OTHERWISE clause is present ("Unsatisfied WHEN
#'   clause and no OTHERWISE clause"); the DATA step stops at that row.
#'
#' A branch can assign several variables: its value is a data frame
#' (`tibble::tibble(a = 1, b = a + 1)`; a later column may use an earlier
#' one, as the statements of a DO block run in order). Call the helper
#' without a name in `dplyr::mutate()`, which unpacks the data frame into
#' its columns. A variable that a branch does not assign keeps its current
#' value on the rows of that branch (a new variable is missing). The values
#' of one variable must have compatible types.
#'
#' Unlike [sas_fn_ifn()] and [sas_fn_ifc()] (the IFN and IFC functions), which
#' evaluate all their arguments on every row, and unlike
#' [dplyr::case_when()], which computes every value on every row and then
#' picks one, a value here is computed only for the rows that take it.
#'
#' @param ... Branches: two-sided formulas `condition ~ value` (in the value
#'   form of `sas_select()`, with `.x`, `when_values ~ value`). A condition gives one value per row or one value for all
#'   rows; a value gives one value (or a one-row data frame) for all rows of
#'   its branch, or one per row.
#' @param .x The SELECT expression of the value form of `sas_select()`;
#'   `NULL`: the left sides are conditions.
#' @param .at The source place of the SELECT statement, `c(line, col)`; the
#'   unmatched-row ERROR reports it.
#' @param .else,.otherwise The value of the rows that no branch takes.
#' @return A vector with one value per row in the common type of the values;
#'   for data-frame branches a data frame (a tibble) with one column per
#'   variable that a branch assigns.
#' @family SAS operators and values
#' @examples
#' df <- data.frame(x = c(4, 0, NA, 9))
#' # an ELSE IF chain; a missing x is false in both conditions
#' dplyr::mutate(
#'   df,
#'   g = sas_if_else(sas_gt(x, 5) ~ "hi", sas_gt(x, 1) ~ "md", .else = "lo")
#' )
#' # the division runs only on the rows where x is not 0 (no NOTE for 1 / 0)
#' dplyr::mutate(
#'   df,
#'   r = sas_if_else(sas_fn_missing(x) ~ -1, sas_ne(x, 0) ~ sas_div(1, x), .else = 0)
#' )
#' # an IF without ELSE: x keeps its value where the condition is false
#' dplyr::mutate(df, x = sas_if_else(sas_gt(x, 5) ~ 5, .else = x))
#' # a SELECT group with WHEN values
#' dplyr::mutate(df, s = sas_select(.x = x, 4 ~ "four", c(0, 9) ~ "zero/nine", .otherwise = "other"))
#' # a DO block that assigns two variables
#' dplyr::mutate(
#'   df,
#'   sas_if_else(sas_gt(x, 1) ~ tibble::tibble(a = x, b = a * 2), .else = tibble::tibble(a = 0, b = 0))
#' )
#' @export
sas_if_else <- function(..., .else) {
  q_else <- rlang::enquo(.else)
  cond_helper(list(...), q_else, parent.frame(), "sas_if_else", NULL)
}

#' @rdname sas_if_else
#' @export
sas_select <- function(..., .x = NULL, .otherwise, .at = NULL) {
  q_other <- rlang::enquo(.otherwise)
  cond_helper(list(...), q_other, parent.frame(), "sas_select", .x, .at)
}

# The shared front of sas_if_else() and sas_select(): the arms (a condition
# or WHEN values, and a value, each an expression and its environment), the
# default (NULL: none) and, for sas_select(), the SELECT value `sel`
# (NULL: the condition form).
cond_helper <- function(dots, q_def, penv, fn, sel, at = NULL) {
  has_sel <- !is.null(sel)
  for (a in dots) {
    if (!rlang::is_formula(a, lhs = TRUE)) {
      rlang::abort(
        paste0(
          "Each branch of `",
          fn,
          "()` must be a two-sided formula `",
          if (has_sel) "values ~ value" else "condition ~ value",
          "`."
        ),
        class = "sasonr_error"
      )
    }
  }
  env <- if (length(dots)) environment(dots[[1L]]) else penv
  arms <- lapply(dots, function(a) {
    ae <- environment(a)
    lhs <- rlang::f_lhs(a)
    cond <- if (has_sel) {
      vals <- if (
        is.call(lhs) && (identical(lhs[[1L]], quote(c)) || identical(lhs[[1L]], quote(list)))
      ) {
        as.list(lhs)[-1L]
      } else {
        list(lhs)
      }
      list(values = lapply(vals, function(v) list(e = v, env = ae)))
    } else {
      list(e = lhs, env = ae)
    }
    list(cond = cond, val = list(e = rlang::f_rhs(a), env = ae))
  })
  def <- if (rlang::quo_is_missing(q_def)) {
    NULL
  } else {
    de <- rlang::quo_get_env(q_def)
    list(e = rlang::quo_get_expr(q_def), env = if (identical(de, emptyenv())) env else de)
  }
  if (!has_sel && !is.null(def)) {
    sp <- cond_splice_else(def)
    if (length(sp$arms)) {
      arms <- c(arms, sp$arms)
      def <- sp$def
    }
  }
  cond_run(arms, def, cs = case_scope(env), env, fn, has_sel, sel, at)
}

# An ELSE IF chain written as nested calls, `sas_if_else(c1 ~ v1, .else =
# sas_if_else(c2 ~ v2, .else = v))`, is the chain `sas_if_else(c1 ~ v1, c2 ~
# v2, .else = v)`: the branches of each `.else` that is a sas_if_else() call
# with literal `condition ~ value` branches (vector values) join the chain,
# so a deep nesting runs as one chain (no scope and row subsets per level).
# Returns the added arms and the last default.
cond_splice_else <- function(def) {
  out <- list(arms = list(), def = def)
  e <- def$e
  if (!cond_is_if_else(e) || any(c("tibble", "data.frame", "tibble_row") %in% all.names(e))) {
    return(out)
  }
  env <- def$env
  pieces <- list()
  repeat {
    if (!cond_is_if_else(e)) {
      break
    }
    a <- as.list(e)[-1L]
    nm <- names(a) %||% rep("", length(a))
    if (any(nzchar(nm) & nm != ".else") || sum(nm == ".else") > 1L) {
      break
    }
    br <- a[!nzchar(nm)]
    # (a formula object injected into the call keeps its own environment)
    ok <- vapply(
      br,
      function(x) {
        is.call(x) &&
          length(x) == 3L &&
          identical(x[[1L]], as.name("~")) &&
          is.null(attr(x, ".Environment"))
      },
      NA
    )
    if (!length(br) || !all(ok)) {
      break
    }
    pieces[[length(pieces) + 1L]] <- lapply(br, function(x) {
      list(cond = list(e = x[[2L]], env = env), val = list(e = x[[3L]], env = env))
    })
    if (any(nm == ".else")) {
      e <- a[[which(nm == ".else")]]
      out$def <- list(e = e, env = env)
    } else {
      out$def <- NULL
      break
    }
  }
  out$arms <- unlist(pieces, recursive = FALSE)
  out
}

# TRUE when `e` is a call of sas_if_else() (also with `sasonr::`).
cond_is_if_else <- function(e) {
  if (!is.call(e)) {
    return(FALSE)
  }
  h <- e[[1L]]
  if (is.call(h) && length(h) == 3L && identical(h[[1L]], quote(`::`))) {
    h <- h[[3L]]
  }
  identical(h, as.name("sas_if_else"))
}

# The rows of a chain: each condition (or WHEN value) evaluated on the rows
# still undecided, each value on the rows of its branch; the work is linear
# (each row in at most one subset per arm, one scatter per arm and column).
# `cs` (case_scope()): where the columns to subset live, inside an outer
# branch its number of rows and the variable it assigns.
cond_run <- function(arms, def, cs, env, fn, has_sel, sel, at = NULL) {
  c1 <- NULL
  if (!has_sel && length(arms)) {
    ac <- arms[[1L]]$cond
    c1 <- case_eval(ac$e, ac$env, cs, NULL)
  }
  lead <- if (has_sel) sel else c1
  n <- if (!is.null(lead) && length(lead) != 1L) length(lead) else cs$n
  if (is.null(n)) {
    n <- if (isTRUE(cs$mask)) dplyr::n() else 1L
  }
  if (is.null(cs$envs) && !isTRUE(cs$mask) && is.null(cs$local)) {
    # vectors outside a data mask: those of that length in the calling
    # environment are the columns
    cs$local <- n
    cs$lenv <- env
  }
  if (has_sel) {
    sel <- val_arg(sel, "the SELECT expression", fn)
    if (length(sel) == 1L) {
      sel <- rep_len(sel, n)
    }
    if (length(sel) != n) {
      abort_unsupported_construct(paste0(
        fn,
        "() with a SELECT expression that is not one value per row"
      ))
    }
  }
  acc <- new.env(parent = emptyenv())
  acc$out <- NULL
  acc$cols <- NULL
  kept <- FALSE
  if (!is.null(def) && is.symbol(def$e)) {
    # a default that is a column (`.else = x`, an IF without ELSE): the rows
    # no branch takes keep its values (one copy instead of a subset and a
    # scatter)
    col <- case_col(as.character(def$e), def$env, cs)
    if (!is.null(col) && length(col) == n && is.atomic(col)) {
      acc$out <- col
      kept <- TRUE
    }
  }
  rem <- seq_len(n)
  for (k in seq_along(arms)) {
    if (!length(rem)) {
      break
    }
    a <- arms[[k]]
    sub <- if (length(rem) == n) NULL else rem
    hold <- if (has_sel) {
      when_hold(a$cond$values, sel[rem], rem, n, cs, fn)
    } else {
      cond <- if (k == 1L) c1 else case_eval(a$cond$e, a$cond$env, cs, sub)
      h <- truth(cond, a$cond$e)
      if (length(h) == 1L) {
        h <- rep_len(h, length(rem))
      }
      h
    }
    if (length(hold) != length(rem)) {
      abort_unsupported_construct(paste0(fn, "() with a condition that is not one value per row"))
    }
    hit <- rem[hold]
    if (length(hit)) {
      v <- case_eval(a$val$e, a$val$env, cs, if (length(hit) == n) NULL else hit, branch = TRUE)
      cond_put(acc, n, hit, v, cs, env, fn)
    }
    rem <- rem[!hold]
  }
  if (kept) {
    rem <- integer()
  }
  if (!is.null(def) && (length(rem) || is.null(acc$out) && is.null(acc$cols))) {
    v <- case_eval(def$e, def$env, cs, if (length(rem) == n) NULL else rem, branch = TRUE)
    cond_put(acc, n, rem, v, cs, env, fn)
    rem <- integer()
  }
  if (length(rem) && fn == "sas_select") {
    if (is.null(at)) {
      rlang::abort(
        c(
          "Unsatisfied WHEN clause and no OTHERWISE clause.",
          i = paste0(
            "No branch of `sas_select()` takes row ",
            rem[1L],
            " and `.otherwise` is not given."
          )
        ),
        class = c("sasonr_select_unmatched", "sasonr_runtime_error", "sasonr_error")
      )
    }
    .fn_sink$event("data.select_unmatched", at = at)
    if (!isTRUE(.fn_sink$engine())) {
      rec <- fn_message_record("data.select_unmatched", at)
      rlang::abort(
        fn_message_body(rec),
        class = c("sasonr_select_unmatched", "sasonr_runtime_error", "sasonr_error")
      )
    }
  }
  if (length(rem)) {
    rlang::abort(
      c(
        paste0("No branch of `", fn, "()` takes row ", rem[1L], " and `.else` is not given."),
        i = "Give `.else`: the variable itself (`x = sas_if_else(c ~ v, .else = x)`) keeps its value."
      ),
      class = "sasonr_error"
    )
  }
  if (!is.null(acc$cols)) {
    return(tibble::new_tibble(lapply(acc$cols, cond_bare), nrow = n))
  }
  if (is.null(acc$out)) {
    # no rows
    acc$out <- rep(NA, n)
  }
  cond_bare(acc$out)
}

# The rows of `rem` (their SELECT values `selr`) that one of the WHEN
# `values` matches: each value evaluated on the rows no earlier value of the
# clause matched.
when_hold <- function(values, selr, rem, n, cs, fn) {
  m <- rep(FALSE, length(rem))
  left <- seq_along(rem)
  for (ve in values) {
    if (!length(left)) {
      break
    }
    rows <- rem[left]
    v <- case_eval(ve$e, ve$env, cs, if (length(rows) == n) NULL else rows)
    if (!length(v) %in% c(1L, length(rows))) {
      abort_unsupported_construct(paste0("a ", fn, "() WHEN value that is not one value per row"))
    }
    eq <- cmp3(selr[left], v, FALSE, fn) == 0L
    eq <- !is.na(eq) & eq
    m[left[eq]] <- TRUE
    left <- left[!eq]
  }
  m
}

# Records the value `v` of the rows `i`: a vector (one variable) or a data
# frame (several; each column scattered on its own, a column first seen
# starts with the current value of its variable, missing when it is new).
cond_put <- function(acc, n, i, v, cs, env, fn) {
  if (is.data.frame(v)) {
    if (!is.null(acc$out)) {
      cond_abort_mixed(fn)
    }
    if (!nrow(v) %in% c(1L, length(i))) {
      abort_unsupported_construct(paste0(
        "a ",
        fn,
        "() branch that is not one row per row of the branch"
      ))
    }
    nms <- names(v)
    if (anyDuplicated(nms) || any(!nzchar(nms))) {
      rlang::abort(
        paste0("A data frame branch of `", fn, "()` must name each variable once."),
        class = "sasonr_error"
      )
    }
    if (is.null(acc$cols)) {
      acc$cols <- list()
    }
    for (nm in nms) {
      cur <- acc$cols[[nm]]
      if (is.null(cur)) {
        col <- case_col(nm, env, cs)
        if (!is.null(col) && length(col) == n && is.atomic(col)) {
          cur <- col
        }
      }
      acc$cols[[nm]] <- case_scatter(cur, n, i, v[[nm]], fn)
    }
    return(invisible())
  }
  if (!is.null(acc$cols)) {
    cond_abort_mixed(fn)
  }
  acc$out <- case_scatter(acc$out, n, i, v, fn)
  invisible()
}

cond_abort_mixed <- function(fn) {
  rlang::abort(
    paste0("The branches of `", fn, "()` must all give data frames or all give vectors."),
    class = "sasonr_error"
  )
}

# A bare column, as dplyr::if_else() gives it.
cond_bare <- function(out) {
  if (!is.object(out) && !is.null(attributes(out))) {
    attributes(out) <- NULL
  }
  out
}

# Where the columns that cond_run() subsets live: inside a dplyr data mask
# its column environments (from the mask's parent up to its top, `mask`
# TRUE); inside a branch of an outer chain the scope of that branch
# (`n` its rows); else none (vectors of the calling environment,
# cond_run()).
case_scope <- function(env) {
  inner <- get0(".sasonr_case", envir = env, inherits = FALSE)
  if (!is.null(inner)) {
    return(inner)
  }
  if (exists(".__tidyeval_data_mask__.", envir = env, inherits = FALSE)) {
    # (the column environments of an rlang data mask lie between the mask
    # and its top environment; without a top only the mask's parent)
    top <- get0(".top_env", envir = env, inherits = FALSE)
    if (!is.environment(top)) {
      top <- parent.env(env)
    }
    envs <- list()
    p <- parent.env(env)
    while (!identical(p, globalenv()) && !identical(p, emptyenv())) {
      envs[[length(envs) + 1L]] <- p
      if (identical(p, top)) {
        break
      }
      p <- parent.env(p)
    }
    return(list(envs = envs, n = NULL, mask = TRUE))
  }
  list(envs = NULL, n = NULL, mask = FALSE)
}

cond_helper_names <- c("sas_if_else", "sas_select")

# `e` evaluated in `env` on the rows `i` (NULL: all rows): the columns it
# names, subset to those rows, are bound in a child environment.  For a
# branch value (`branch`) the variables a data frame branch names are bound
# too (their current values); a nested sas_if_else() or sas_select() call
# sees the number of rows of its branch.
case_eval <- function(e, env, cs, i, branch = FALSE) {
  if (!(is.call(e) || is.symbol(e))) {
    return(eval(e, env))
  }
  nested <- FALSE
  vars <- NULL
  if (is.call(e)) {
    an <- all.names(e)
    # a sas_expr() call finds its columns in the scope of these rows
    nested <- "sas_expr" %in% an
    if (branch) {
      nested <- nested || cond_is_helper(e)
      if (any(c("tibble", "data.frame", "tibble_row") %in% an)) {
        vars <- cond_arg_names(e)
      }
    }
  }
  if (is.null(i)) {
    return(eval(e, env))
  }
  vars <- unique(c(all.vars(e), vars))
  sub <- NULL
  for (v in vars) {
    x <- case_col(v, env, cs)
    if (is.null(x)) {
      next
    }
    if (is.null(sub)) {
      sub <- new.env(parent = env)
    }
    assign(v, x[i], envir = sub)
  }
  if (is.null(sub)) {
    if (!nested) {
      return(eval(e, env))
    }
    sub <- new.env(parent = env)
  }
  sub$.sasonr_case <- list(
    envs = list(sub),
    n = length(i),
    mask = FALSE,
    outer = cs,
    outer_env = env,
    rows = i
  )
  eval(e, sub)
}

# TRUE when `e` is a call of sas_if_else() or sas_select() (also with
# `sasonr::`).
cond_is_helper <- function(e) {
  h <- e[[1L]]
  if (is.call(h) && length(h) == 3L && identical(h[[1L]], quote(`::`))) {
    h <- h[[3L]]
  }
  is.symbol(h) && as.character(h) %in% cond_helper_names
}

# TRUE when the value `e` (generated code) keeps the current values of
# variables it does not name as symbols: a sas_if_else() or sas_select()
# call with a data frame branch (the variables a branch does not assign keep
# their values).
cond_keeps <- function(e) {
  is.call(e) && cond_is_helper(e) && any(c("tibble", "data.frame", "tibble_row") %in% all.names(e))
}

# The names of the named arguments of the calls in `e` (the variables a
# data frame branch assigns).
cond_arg_names <- function(e) {
  out <- character()
  stack <- list(e)
  while (length(stack)) {
    x <- stack[[length(stack)]]
    stack[[length(stack)]] <- NULL
    if (!is.call(x)) {
      next
    }
    nm <- names(x)
    if (!is.null(nm)) {
      out <- c(out, nm[nzchar(nm)])
    }
    for (a in as.list(x)[-1L]) {
      if (is.call(a)) {
        stack[[length(stack) + 1L]] <- a
      }
    }
  }
  unique(out)
}

# The column `v` of the scope `cs` seen from `env`, or NULL when `v` is not
# a column.
case_col <- function(v, env, cs) {
  if (!is.null(cs$local)) {
    x <- get0(v, envir = cs$lenv %||% env, inherits = FALSE)
    return(if (is.atomic(x) && length(x) == cs$local) x)
  }
  for (ce in cs$envs) {
    if (exists(v, envir = ce, inherits = FALSE)) {
      return(get(v, envir = ce, inherits = FALSE))
    }
  }
  NULL
}

# `out` (NULL: not yet made) of length `n` with the rows `i` set to `v`, in
# the common type (as dplyr::if_else()); types that do not combine fail.
case_scatter <- function(out, n, i, v, fn) {
  if (!length(v) %in% c(1L, length(i))) {
    abort_unsupported_construct(paste0("a ", fn, "() branch that is not one value per row"))
  }
  if (is.null(out)) {
    out <- vctrs::vec_init(vctrs::vec_ptype(v), n)
  } else {
    ptype <- tryCatch(vctrs::vec_ptype2(v, out), vctrs_error_incompatible_type = function(e) {
      rlang::abort(
        paste0("The branches of `", fn, "()` give values of types that do not combine."),
        class = "sasonr_error",
        parent = e
      )
    })
    out <- vctrs::vec_cast(out, ptype)
    v <- vctrs::vec_cast(v, ptype)
  }
  if (length(i)) {
    out <- vctrs::vec_assign(out, i, v)
  }
  out
}
