# Row-independent expressions of a row-by-row step, computed once per step ------
#
# In the loop of a row-by-row step (sas_rt_step_loop()) an expression whose
# operands are constants and variables that only the step's one SET statement
# writes has, in every iteration after the SET statement, the value that the
# same expression has over the input columns at the observation just read.
# Such an expression (calls of the value layer and of the functions in
# `hoist_fns`, which keep nothing from one call to the next) is computed once
# over the columns before the loop, and the loop reads the element of the
# observation it is at (`.hoist1[[.hoist_p]]`).
#
# The computation over the columns is kept only when it records nothing: a
# data error, a NOTE, a missing-value place, a warning, a message or an error
# of any row (all of them belong to the iterations that reach the call, and
# to their order) makes the loop call the expression per row as written.  The
# whole run-time state of the step is set aside while the columns are
# computed (a state of its own, then compared with its start).
#
# The step's printed code does not change: this is how the loop runs.  Which
# variables a statement may write is read from the loop's code: a statement
# that may write variables that the code does not name (a call that receives
# the PDV, other than the known helpers below) stops the hoisting of the step.

# Functions of the SAS function table whose calls may be computed over the
# columns: every function except those that depend on the time of the call,
# on earlier calls (LAG, DIF, the PRX functions) or on the session (EXIST,
# SYMGET).
hoist_fn_deny <- c(
  "date",
  "datetime",
  "time",
  "today",
  "dif",
  "lag",
  "exist",
  "prxparse",
  "prxmatch",
  "prxchange",
  "symget"
)

# The value layer and the operators of translated code.
hoist_value_fns <- c(
  "sas_eq",
  "sas_ne",
  "sas_lt",
  "sas_le",
  "sas_gt",
  "sas_ge",
  "sas_in",
  "sas_between",
  "sas_true",
  "sas_not",
  "sas_and",
  "sas_or",
  "sas_add",
  "sas_sub",
  "sas_mul",
  "sas_div",
  "sas_pow",
  "sas_neg",
  "sas_concat",
  "sas_max_op",
  "sas_min_op",
  "sas_as_char",
  "sas_rt_arith",
  "sas_rt_div",
  "sas_rt_pow",
  "sas_rt_neg",
  "sas_rt_chain",
  "sas_rt_mv_res"
)

# Whether `name` (a function's R name) may be computed over the columns.
hoist_fn_ok <- function(name) {
  if (name %in% hoist_value_fns) {
    return(TRUE)
  }
  if (!startsWith(name, "sas_fn_")) {
    return(FALSE)
  }
  fn <- substring(name, 8L)
  !fn %in% hoist_fn_deny && toupper(fn) %in% hoist_registry_names()
}

hoist_registry_names <- function() {
  reg <- fn_layer_ok$hoist_names
  if (is.null(reg)) {
    reg <- sas_feature_registry("functions")
    reg <- fn_layer_ok$hoist_names <- toupper(reg$name[reg$kind == "function"])
  }
  reg
}

# The rows from which a step's loop is rewritten: those of a compiled loop
# (development runs set fewer, to rewrite the loops of small steps too).
hoist_min_rows <- function() {
  n <- getOption("sasonr.hoist_min_rows") %||% Sys.getenv("SASONR_HOIST_MIN_ROWS")
  n <- suppressWarnings(as.integer(n))
  # empty or not a number: not set
  if (length(n) != 1L || is.na(n)) fast_rows else n
}

# The loop `code` (`repeat { ... }`) of step state `st` evaluated in `env`,
# with its row-independent expressions read from columns computed here.
hoist_row_loop <- function(code, env, st) {
  r <- hoist_reader(st)
  if (is.null(r) || !is.call(code) || !identical(code[[1]], quote(`repeat`))) {
    return(code)
  }
  # the block that holds the SET statement: the loop's block, or the one-pass
  # block of a step with DELETE, RETURN or a subsetting IF
  body <- code[[2]]
  path <- hoist_read_at(body, env, r)
  if (is.null(path)) {
    return(code)
  }
  written <- hoist_written(body, env)
  if (anyNA(written)) {
    return(code)
  }
  free <- setdiff(r$vars, c(written, names(st$reset), "_n_", "_error_"))
  if (!length(free)) {
    return(code)
  }
  block <- if (is.null(path$inner)) body else body[[path$inner]][[2]]
  # a step that a STOP statement may end early is not computed over all the
  # columns (most of them would not be read)
  hx <- if (hoist_count_calls(body, "sas_rt_stop_step") == 0L) {
    hoist_block(block, path$pos, free, written, env, r)
  } else {
    list(block = block, vals = list())
  }
  block <- hx$block
  for (nm in names(hx$vals)) {
    assign(nm, hx$vals[[nm]], envir = env)
  }
  # the free variables that the loop no longer reads are not copied into the
  # PDV (hoist_lazy())
  used <- hoist_used(hoist_put_block(body, path, block), env)
  lazy <- if (anyNA(used)) character() else hoist_lazy_vars(r, setdiff(free, used))
  if (!length(hx$vals) && !length(lazy)) {
    return(code)
  }
  at <- list(rlang::call2("<-", quote(.hoist_p), rlang::call2("$", path$sym, quote(p))))
  if (length(lazy)) {
    hoist_lazy(st, r, lazy)
    at <- c(at, list(quote(pdv$.hoist_p <- .hoist_p)))
  }
  code[[2]] <- hoist_put_block(body, path, hoist_insert(block, path$pos, at))
  code
}

# The statements of `block` after the SET statement (position `pos`) with their
# row-independent expressions replaced by reads of columns (`block`), and the
# columns that were kept (`vals`, by name). `free`: the variables only the SET
# statement of reader `r` writes; `written`: the loop's assignments.
hoist_block <- function(block, pos, free, written, env, r) {
  hx <- new.env(parent = emptyenv())
  hx$free <- free
  hx$exprs <- list()
  # the columns the expressions are computed over: the input columns, and the
  # values of the variables derived from them
  cols <- list2env(stats::setNames(r$cols, r$vars), parent = emptyenv())
  vals <- list()
  for (i in seq_along(block)[-seq_len(pos)]) {
    before <- names(hx$exprs)
    block[[i]] <- hoist_walk(block[[i]], hx)
    new <- setdiff(names(hx$exprs), before)
    if (!length(new)) {
      next
    }
    got <- hoist_compute(hx$exprs[new], env, cols, r$n)
    vals <- c(vals, got)
    # the expressions whose columns were not kept are put back
    block[[i]] <- hoist_restore(block[[i]], hx$exprs[setdiff(new, names(got))])
    # a variable that only this statement assigns, here, from such a column:
    # after it the variable holds the column's value in every iteration
    v <- hoist_derived(block[[i]], names(got), written)
    if (!is.null(v)) {
      hx$free <- c(hx$free, v$var)
      assign(v$var, got[[v$col]], envir = cols)
    }
  }
  list(block = block, vals = vals)
}

# `block` with the statements `at` after its statement `pos`.
hoist_insert <- function(block, pos, at) {
  as.call(c(as.list(block)[seq_len(pos)], at, as.list(block)[-seq_len(pos)]))
}

# `body` with the block that holds the SET statement replaced by `block`.
hoist_put_block <- function(body, path, block) {
  if (is.null(path$inner)) {
    return(block)
  }
  body[[path$inner]][[2]] <- block
  body
}

# The variable that statement `s`, `pdv$v <- .hoistK[[.hoist_p]]` with `.hoistK`
# one of the columns `cols`, derives from that column (`list(var, col)`), when
# no other assignment of the loop (`written`, one entry per assignment) writes
# it; NULL otherwise.
hoist_derived <- function(s, cols, written) {
  if (!is.call(s) || !identical(s[[1]], quote(`<-`))) {
    return(NULL)
  }
  lhs <- s[[2]]
  rhs <- s[[3]]
  target <- is.call(lhs) &&
    identical(lhs[[1]], quote(`$`)) &&
    identical(lhs[[2]], quote(pdv)) &&
    is.name(lhs[[3]])
  col <- is.call(rhs) &&
    identical(rhs[[1]], quote(`[[`)) &&
    is.name(rhs[[2]]) &&
    as.character(rhs[[2]]) %in% cols &&
    identical(rhs[[3]], quote(.hoist_p))
  if (!target || !col) {
    return(NULL)
  }
  v <- as.character(lhs[[3]])
  if (sum(written == v) != 1L || v %in% c("_n_", "_error_")) {
    return(NULL)
  }
  list(var = v, col = as.character(rhs[[2]]))
}

# The one SET reader of a step whose loop may be rewritten, or NULL.
hoist_reader <- function(st) {
  if (length(st$readers) != 1L || !is.null(st$inf)) {
    return(NULL)
  }
  if (!isTRUE(getOption("sasonr.strict", TRUE))) {
    return(NULL)
  }
  r <- st$readers[[1]]
  if (!identical(r$kind, "set") || !is.null(r$rows) || r$n < 1L || !is.character(r$vars)) {
    return(NULL)
  }
  r
}

# Where the SET statement of reader `r` stands: `pos` in the loop's block, or
# in the one-pass block `inner` (`repeat { ...; break }`) of that block; `sym`
# the reader's name. NULL unless the loop calls sas_rt_set_next() once, there,
# for `r`.
hoist_read_at <- function(body, env, r) {
  if (hoist_count_calls(body, "sas_rt_set_next") != 1L) {
    return(NULL)
  }
  is_read <- function(s) {
    is.call(s) &&
      identical(s[[1]], quote(sas_rt_set_next)) &&
      length(s) == 3L &&
      is.name(s[[2]]) &&
      identical(s[[3]], quote(pdv)) &&
      identical(get0(as.character(s[[2]]), envir = env, inherits = FALSE), r)
  }
  if (!is.call(body) || !identical(body[[1]], quote(`{`))) {
    return(NULL)
  }
  for (i in seq_along(body)[-1]) {
    s <- body[[i]]
    if (is_read(s)) {
      return(list(pos = i, inner = NULL, sym = s[[2]]))
    }
    if (is.call(s) && identical(s[[1]], quote(`repeat`)) && is.call(s[[2]])) {
      b <- s[[2]]
      if (identical(b[[1]], quote(`{`))) {
        for (j in seq_along(b)[-1]) {
          if (is_read(b[[j]])) return(list(pos = j, inner = i, sym = b[[j]][[2]]))
        }
      }
    }
  }
  NULL
}

hoist_count_calls <- function(e, name) {
  if (!is.call(e)) {
    return(0L)
  }
  n <- if (identical(e[[1]], as.name(name))) 1L else 0L
  for (a in as.list(e)) {
    n <- n + hoist_count_calls(a, name)
  }
  n
}

# The helpers that receive the PDV or the step state, and what they write:
# the reader (its variables, the free variables), the error flag, nothing.
hoist_pdv_helpers <- list(
  sas_rt_set_next = character(),
  sas_rt_err_sync = "_error_",
  sas_rt_write_pdv = character(),
  sas_rt_iter_begin = character(),
  sas_rt_iter_end = character()
)

# The variables the loop's code may write; NA when it may write variables it
# does not name.
hoist_written <- function(e, env) {
  out <- character()
  walk <- function(e) {
    if (is.name(e)) {
      if (identical(e, quote(pdv)) || identical(e, quote(.st))) {
        out <<- NA_character_
      }
      return()
    }
    if (!is.call(e)) {
      return()
    }
    f <- e[[1]]
    args <- as.list(e)[-1]
    if (identical(f, quote(`<-`)) || identical(f, quote(`=`))) {
      out <<- c(out, hoist_target(e[[2]], env))
      walk(e[[3]])
      return()
    }
    if ((identical(f, quote(`$`)) || identical(f, quote(`[[`))) && identical(e[[2]], quote(pdv))) {
      # a read of a variable (a computed name reads; it writes nothing)
      for (a in args[-1]) {
        walk(a)
      }
      return()
    }
    if (is.name(f) && as.character(f) %in% names(hoist_pdv_helpers)) {
      out <<- c(out, hoist_pdv_helpers[[as.character(f)]])
      for (a in args) {
        if (!identical(a, quote(pdv)) && !identical(a, quote(.st))) walk(a)
      }
      return()
    }
    if (is.name(f) && as.character(f) %in% c("function", "quote")) {
      # a function written in the loop (the right operand of AND/OR with a
      # short circuit): its body counts as code of the loop
      for (a in args) {
        walk(a)
      }
      return()
    }
    walk(f)
    for (a in args) {
      walk(a)
    }
  }
  walk(e)
  # (one entry per assignment: hoist_derived() counts them)
  if (anyNA(out)) NA_character_ else out
}

# The variables an assignment to `lhs` writes (NA: not known).
hoist_target <- function(lhs, env) {
  if (is.name(lhs)) {
    return(if (identical(lhs, quote(pdv)) || identical(lhs, quote(.st))) NA_character_)
  }
  if (!is.call(lhs)) {
    return(NA_character_)
  }
  f <- lhs[[1]]
  if ((identical(f, quote(`$`)) || identical(f, quote(`[[`))) && identical(lhs[[2]], quote(pdv))) {
    k <- lhs[[3]]
    if (is.name(k) && identical(f, quote(`$`))) {
      return(as.character(k))
    }
    if (is.character(k) && length(k) == 1L) {
      return(k)
    }
    # an array element: `pdv[[.arr_a[i]]]`, any variable of the array
    if (is.call(k) && identical(k[[1]], quote(`[`)) && is.name(k[[2]])) {
      vars <- get0(as.character(k[[2]]), envir = env, inherits = FALSE)
      if (is.character(vars) && startsWith(as.character(k[[2]]), ".arr_")) return(vars)
    }
    return(NA_character_)
  }
  # an assignment to a part of another object (`.ta_a[i] <- ...`, `x$y <- ...`)
  root <- lhs
  while (is.call(root)) {
    root <- root[[2]]
  }
  if (identical(root, quote(pdv)) || identical(root, quote(.st))) NA_character_ else character()
}

# `e` with its row-independent expressions replaced by `.hoistK[[.hoist_p]]`
# (the expressions in `hx$exprs`, by name).
hoist_walk <- function(e, hx) {
  if (!is.call(e)) {
    return(e)
  }
  bare <- identical(e[[1]], quote(`$`)) || identical(e[[1]], quote(`[[`))
  if (!bare && hoist_ok(e, hx$free) && hoist_reads(e, hx$free)) {
    nm <- paste0(".hoist", length(hx$exprs) + 1L)
    hx$exprs[[nm]] <- e
    return(rlang::call2("[[", as.name(nm), quote(.hoist_p)))
  }
  f <- e[[1]]
  if (identical(f, quote(`<-`)) || identical(f, quote(`=`))) {
    e[[3]] <- hoist_walk(e[[3]], hx)
    return(e)
  }
  if (is.name(f) && as.character(f) %in% c("function", "quote", "$", "[[")) {
    return(e)
  }
  for (i in seq_along(e)[-1]) {
    if (!is.null(e[[i]]) && !identical(e[[i]], quote(expr = ))) {
      e[[i]] <- hoist_walk(e[[i]], hx)
    }
  }
  e
}

# Whether `e` is a constant, a free variable or a call of a function that may
# be computed over the columns on such operands.
hoist_ok <- function(e, free) {
  if (is.null(e) || (is.atomic(e) && length(e) <= 1L)) {
    return(TRUE)
  }
  if (is.name(e)) {
    return(FALSE)
  }
  if (!is.call(e) || !is.name(e[[1]])) {
    return(FALSE)
  }
  f <- as.character(e[[1]])
  args <- as.list(e)[-1]
  if (f == "$" || f == "[[") {
    return(
      identical(e[[2]], quote(pdv)) &&
        length(e) == 3L &&
        (is.name(e[[3]]) || is.character(e[[3]])) &&
        as.character(e[[3]]) %in% free
    )
  }
  if (f == "c" || f == "list") {
    return(all(vapply(args, hoist_ok, NA, free = free)))
  }
  if (f == "-" && length(args) == 1L) {
    return(is.numeric(args[[1]]))
  }
  if (f == "sas_rt_fcall") {
    # sas_rt_fcall("name", sas_fn_name, ...)
    return(
      length(args) >= 2L &&
        is.character(args[[1]]) &&
        is.name(args[[2]]) &&
        identical(as.character(args[[2]]), paste0("sas_fn_", args[[1]])) &&
        hoist_fn_ok(as.character(args[[2]])) &&
        all(vapply(args[-(1:2)], hoist_ok, NA, free = free))
    )
  }
  hoist_fn_ok(f) && all(vapply(args, hoist_ok, NA, free = free))
}

# Whether `e` reads a free variable.
hoist_reads <- function(e, free) {
  if (!is.call(e)) {
    return(FALSE)
  }
  if (identical(e[[1]], quote(`$`)) || identical(e[[1]], quote(`[[`))) {
    return(identical(e[[2]], quote(pdv)))
  }
  any(vapply(as.list(e)[-1], hoist_reads, NA, free = free))
}

# The columns of the expressions `exprs` (named), computed in a frame below
# `env` where `pdv` holds the input columns `cols`: those that recorded
# nothing and have one atomic value per observation.
hoist_compute <- function(exprs, env, cols, n) {
  act <- .active
  if (!is.null(.fn_state$fn_layer)) {
    return(list())
  }
  frame <- new.env(parent = env)
  frame$pdv <- cols
  old_rt <- act$rt
  old_ct <- act$ct
  on.exit(
    {
      act$rt <- old_rt
      act$ct <- old_ct
    },
    add = TRUE
  )
  record <- function(c) {
    stop(structure(
      class = c("sasonr_hoist_record", "error", "condition"),
      list(message = "", call = NULL)
    ))
  }
  out <- list()
  for (nm in names(exprs)) {
    rt <- act$rt <- new_rt_state()
    ct <- act$ct <- new_ct_state()
    start_rt <- as.list(rt, all.names = TRUE)
    start_ct <- as.list(ct, all.names = TRUE)
    res <- tryCatch(
      withCallingHandlers(eval(exprs[[nm]], frame), condition = record),
      error = function(e) NULL
    )
    .fn_state$fn_layer <- NULL
    clean <- hoist_same(rt, start_rt) && hoist_same(ct, start_ct)
    if (
      clean &&
        is.atomic(res) &&
        length(res) == n &&
        is.null(attributes(res)) &&
        typeof(res) %in% c("double", "character", "logical", "integer")
    ) {
      out[[nm]] <- res
    }
  }
  out
}

# Whether the state environment `s` holds what it held at `start` (its values
# as a list).
hoist_same <- function(s, start) {
  now <- as.list(s, all.names = TRUE)
  setequal(names(now), names(start)) && identical(now[names(start)], start)
}

# `e` with the reads `.hoistK[[.hoist_p]]` of the expressions in `exprs` put
# back.
hoist_restore <- function(e, exprs) {
  if (!length(exprs) || !is.call(e)) {
    return(e)
  }
  if (
    identical(e[[1]], quote(`[[`)) &&
      is.name(e[[2]]) &&
      as.character(e[[2]]) %in% names(exprs) &&
      identical(e[[3]], quote(.hoist_p))
  ) {
    return(exprs[[as.character(e[[2]])]])
  }
  for (i in seq_along(e)[-1]) {
    if (!is.null(e[[i]]) && !identical(e[[i]], quote(expr = ))) {
      e[[i]] <- hoist_restore(e[[i]], exprs)
    }
  }
  e
}

# Lazy columns -------------------------------------------------------------------
#
# A free variable that the loop's code does not read (once the hoisted
# expressions read their columns) is not copied into the PDV per observation:
# its value is the input column at the observation the PDV holds
# (`pdv$.hoist_p`, 0 before the first read). The output buffers record that
# observation and take the values from the column at the end of the step
# (sas_rt_step_output()); the error dump puts the values into the PDV first
# (hoist_lazy_fill()).

# The variables the loop's code reads; NA when it reads variables it does not
# name.
hoist_used <- function(e, env) {
  out <- character()
  walk <- function(e) {
    if (!is.call(e)) {
      return()
    }
    f <- e[[1]]
    if ((identical(f, quote(`$`)) || identical(f, quote(`[[`))) && identical(e[[2]], quote(pdv))) {
      k <- e[[3]]
      arr <- if (is.call(k) && identical(k[[1]], quote(`[`)) && is.name(k[[2]])) {
        as.character(k[[2]])
      }
      if (is.name(k) && identical(f, quote(`$`))) {
        out <<- c(out, as.character(k))
      } else if (is.character(k) && length(k) == 1L) {
        out <<- c(out, k)
      } else if (
        !is.null(arr) &&
          startsWith(arr, ".arr_") &&
          is.character(get0(arr, envir = env, inherits = FALSE))
      ) {
        out <<- c(out, get0(arr, envir = env, inherits = FALSE))
        walk(k)
      } else {
        out <<- c(out, NA_character_)
      }
      return()
    }
    for (a in as.list(e)) {
      walk(a)
    }
  }
  walk(e)
  if (anyNA(out)) NA_character_ else unique(out)
}

# The variables of `vars` whose input columns are plain vectors (a value per
# observation without attributes, as the PDV holds it).
hoist_lazy_vars <- function(r, vars) {
  cols <- stats::setNames(r$cols, r$vars)[vars]
  ok <- vapply(
    cols,
    function(x) is.null(attributes(x)) && typeof(x) %in% c("double", "character"),
    NA
  )
  vars[ok]
}

# Make the variables `lazy` of reader `r` lazy: the reader copies the other
# variables, each output buffer records the observation instead of their
# values.
hoist_lazy <- function(st, r, lazy) {
  keep <- !r$vars %in% lazy
  cols <- stats::setNames(r$cols[!keep], r$vars[!keep])
  r$cols <- r$cols[keep]
  r$vars <- r$vars[keep]
  if (!is.null(r$fast)) {
    r$fast <- obs_reader(r$cols, r$vars)
  }
  st$lazy <- cols
  st$pdv$.hoist_p <- 0L
  for (b in st$bufs) {
    lz <- intersect(b$vars, lazy)
    if (!length(lz)) {
      next
    }
    b$gather <- list(vars = b$vars, types = b$types, cols = cols[lz], proto = st$proto[lz])
    sel <- match(setdiff(b$vars, lz), b$vars)
    b$vars <- c(b$vars[sel], ".hoist_p")
    b$types <- c(b$types[sel], "integer")
    b$chr <- c(b$chr[sel], FALSE)
    b$cols <- c(b$cols[sel], list(integer(b$cap)))
    if (!is.null(b$fast)) {
      b$fast <- out_writer(b)
    }
  }
  invisible()
}

# The values of the lazy variables at the observation the PDV holds, into the
# PDV.
hoist_lazy_fill <- function(st, pdv) {
  p <- pdv$.hoist_p
  if (is.null(st$lazy) || is.null(p) || p < 1L) {
    return(invisible())
  }
  list2env(lapply(st$lazy, `[[`, p), envir = pdv)
  invisible()
}

# The columns of an output buffer with lazy variables (`cols`, named by
# `b$vars`), in the order of its variables, and their types.
hoist_gather <- function(b, cols) {
  g <- b$gather
  p <- cols[[".hoist_p"]]
  first <- p < 1L
  if (any(first)) {
    p[first] <- NA_integer_
  }
  out <- lapply(g$vars, function(v) {
    if (is.null(g$cols[[v]])) {
      return(cols[[v]])
    }
    x <- g$cols[[v]][p]
    if (any(first)) {
      x[first] <- g$proto[[v]]
    }
    x
  })
  names(out) <- g$vars
  out
}
