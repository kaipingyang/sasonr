# Row-by-row (L3) DATA steps: the run-time frame of the generated loop.
#
# The generated code of an L3 step (gen_row_step()) shows the step's own
# statements; the helpers below hold the rest:
#
#   * the step state (sas_rt_step_state()): the program data vector, the
#     values each iteration resets, the output buffers, the error dump;
#   * the PDV is an environment with one binding per variable (`pdv$x`), so
#     a statement or a helper changes a value in place, without copying the
#     other variables;
#   * the readers of SET, MERGE and UPDATE hold the columns of their input and
#     copy the values of one observation into the PDV by position;
#   * OUTPUT writes the values into column buffers, one per variable of each
#     output data set, that grow by doubling and become a tibble once, at the
#     end of the step (sas_rt_step_output());
#   * DELETE, RETURN and the subsetting IF end the iteration as control flow
#     (`break` out of the iteration's block, `.status` says how it ended);
#     the end of the input and STOP end the step through one condition
#     handler per step (sas_rt_step_loop());
#   * `_ERROR_`, the data-error NOTEs and the PDV dump are looked at only when
#     a flag is set (sas_rt_iter_end()).
#
# The loop runs as byte code, compiled once per step.

# The values of variables `vars` of a PDV (an environment, or a list) as a
# named list, and the PDV after assigning the named list `values`.
pdv_get <- function(pdv, vars) {
  if (is.environment(pdv)) mget(vars, envir = pdv) else pdv[vars]
}
pdv_set <- function(pdv, values) {
  if (is.environment(pdv)) {
    if (length(values)) list2env(values, envir = pdv)
  } else {
    pdv[names(values)] <- values
  }
  pdv
}

#' Start the state of a row-by-row DATA step
#'
#' `pdv`: the initial program data vector (a named list); `reset`: the
#' variables set to their initial value at the start of each iteration;
#' `outputs`: the variables written to each output data set; `dump`: the
#' error dump spec ([sas_rt_dump_spec()]); `readers`: the reader objects of
#' its SET, MERGE and INPUT statements; `inf`: the INFILE stream of its INPUT
#' statements; `why`: the reason an iteration that ran no reader is not
#' supported, if it is not; `drive`: the readers whose observations drive the
#' iterations; `implicit`: the step writes its data sets by the implicit
#' OUTPUT. The state holds the PDV as an environment (`st$pdv`) and the
#' frame of the step (its log buffer).
#' @export
#' @keywords internal
sas_rt_step_state <- function(
  pdv,
  reset = character(),
  outputs = list(),
  dump = NULL,
  readers = list(),
  inf = NULL,
  drive = list(),
  implicit = FALSE,
  why = NULL
) {
  st <- new.env(parent = emptyenv())
  st$env <- parent.frame()
  st$readers <- readers
  st$inf <- inf
  st$why <- why
  st$proto <- pdv
  st$pdv <- list2env(pdv, envir = new.env(parent = emptyenv(), size = max(29L, length(pdv))))
  st$reset <- pdv[reset]
  st$vars <- outputs
  # the rows the driving readers hold (`drive`: not POINT= readers, not
  # `if 0 then set`): the loop is compiled when they are many
  # (sas_rt_step_loop()), and the data sets the implicit OUTPUT writes start
  # with room for all of them; other output buffers start with 64 rows.
  # A buffer doubles when it is full.
  rows <- 0L
  for (r in drive) {
    rows <- rows + as.integer(r$n)
  }
  cap <- if (implicit) 64L + rows else 64L
  st$bufs <- lapply(outputs, function(vars) out_buffer(pdv[vars], cap))
  st$compile <- rows >= fast_rows
  st$rows <- rows
  st$n <- 0L
  # the iterations the engine runs again (rerun_rows.R): `_N_` of each, then
  # of the iteration that meets the end of the input
  keep <- .active$rt$row_keep
  st$n_map <- if (!is.null(keep)) c(keep, .active$rt$row_n + 1L)
  st$dump <- dump
  st
}

# An output buffer: one column per variable, of the type of its initial
# value, `n` observations written so far.
out_buffer <- function(proto, cap) {
  b <- new.env(parent = emptyenv())
  b$vars <- names(proto)
  b$types <- vapply(proto, typeof, "", USE.NAMES = FALSE)
  b$chr <- b$types == "character"
  b$cols <- lapply(b$types, vector, length = cap)
  b$cap <- cap
  b$n <- 0L
  b$fast <- if (cap >= fast_rows) out_writer(b)
  b
}

# Reading a value from the PDV by a computed name (`pdv[[v]]`) costs several
# times what a name written in the code (`pdv$x`) costs.  A reader or buffer
# with many observations gets a function written for its variables, one
# statement per variable (compiled once): from `fast_rows` observations on,
# where the time it saves exceeds the time it takes to compile.
fast_rows <- 2048L

# A function of the statements `body` with arguments `args`, compiled, whose
# enclosure holds the values `vals`.  `body` is `pre`, then `items` (one
# statement per variable) between `inner_pre` and `inner_post`, then `post`.
fast_fn <- function(
  args,
  items,
  vals,
  pre = list(),
  post = list(quote(invisible())),
  inner_pre = list(),
  inner_post = list(),
  pass = names(args)
) {
  env <- list2env(vals, envir = new.env(parent = asNamespace("sasonr")))
  cmp_items_fn(args, items, env, pre, post, inner_pre, inner_post, pass)
}

# The byte compiler's time grows with the square of the constants of the
# function it compiles (each new constant is compared with all the earlier
# ones), so the statements of a function written for thousands of variables
# took minutes to compile.  Up to `cmp_chunk` items the function is compiled
# as written; more items are split into compiled pieces of `cmp_chunk` items
# (`inner_pre`, the items, `inner_post`), functions of the variables `pass`
# that the outer function (`pre`, the calls of the pieces in order, `post`)
# calls: time linear in the items.
cmp_chunk <- 128L

cmp_items_fn <- function(args, items, env, pre, post, inner_pre, inner_post, pass) {
  if (length(items) <= cmp_chunk) {
    body <- c(pre, inner_pre, items, inner_post, post)
    return(compiler::cmpfun(rlang::new_function(args, rlang::call2("{", !!!body), env = env)))
  }
  pieces <- split(items, ceiling(seq_along(items) / cmp_chunk))
  piece_args <- stats::setNames(rep(list(rlang::missing_arg()), length(pass)), pass)
  calls <- vector("list", length(pieces))
  for (k in seq_along(pieces)) {
    nm <- paste0(".piece", k)
    body <- c(inner_pre, unname(pieces[[k]]), inner_post, list(NULL))
    fn <- rlang::new_function(piece_args, rlang::call2("{", !!!body), env = env)
    assign(nm, compiler::cmpfun(fn), envir = env)
    calls[[k]] <- rlang::call2(nm, !!!rlang::syms(pass))
  }
  body <- c(pre, calls, post)
  compiler::cmpfun(rlang::new_function(args, rlang::call2("{", !!!body), env = env))
}

pdv_sym <- function(v) rlang::call2("$", quote(pdv), as.name(v))

# The writer of buffer `b`: `function(pdv, n)` writes observation `n`.
out_writer <- function(b) {
  body <- lapply(seq_along(b$vars), function(i) {
    set <- rlang::call2(
      "<-",
      rlang::call2("[[", rlang::call2("[[", quote(cols), i), quote(n)),
      quote(v)
    )
    get <- rlang::call2("<-", quote(v), pdv_sym(b$vars[[i]]))
    if (b$chr[[i]]) {
      check <- rlang::call2(
        "if",
        quote(!is.character(v)),
        rlang::call2("out_type_error", quote(b), b$vars[[i]], quote(cols))
      )
      rlang::call2("{", get, check, set)
    } else {
      rlang::call2(
        "<-",
        rlang::call2("[[", rlang::call2("[[", quote(cols), i), quote(n)),
        pdv_sym(b$vars[[i]])
      )
    }
  })
  fast_fn(
    rlang::pairlist2(pdv = , n = ),
    body,
    list(b = b),
    inner_pre = list(quote(cols <- b$cols), quote(b$cols <- NULL)),
    inner_post = list(quote(b$cols <- cols))
  )
}

out_type_error <- function(b, v, cols) {
  b$cols <- cols
  abort_runtime(paste0("a value of another type than the character variable ", v))
}

# The reader of columns `cols` named `vars`: `function(pdv, p)` copies
# observation `p` into the PDV.
obs_reader <- function(cols, vars) {
  # (sprintf(): no names for no variables)
  syms <- sprintf(".c%d", seq_along(vars))
  body <- lapply(seq_along(vars), function(j) {
    rlang::call2("<-", pdv_sym(vars[[j]]), rlang::call2("[[", as.name(syms[[j]]), quote(p)))
  })
  fast_fn(rlang::pairlist2(pdv = , p = ), body, stats::setNames(cols, syms))
}

#' Run the loop of a row-by-row step
#'
#' `loop` (the generated `repeat` loop) runs in the frame of the step; when
#' the readers of the step have many observations (`st$compile`) it is
#' compiled to byte code first, once. The end of a reader's input and STOP
#' end the step with a condition: its handler finishes the iteration that
#' was running (sas_rt_iter_end() with status "stop").
#' @export
#' @keywords internal
sas_rt_step_loop <- function(st, loop) {
  env <- parent.frame()
  code <- substitute(loop)
  # the expressions that depend only on what the SET statement reads are
  # computed over the input columns first, and the loop's own helpers are
  # written for this step (rowstep_hoist.R)
  hoisted <- if (st$rows >= hoist_min_rows()) {
    frame_specialize(hoist_row_loop(code, env, st), env, st)
  } else {
    code
  }
  # compiled also when its DO loops with constant bounds make the iterations
  # of its statements many (a DO loop of thousands of iterations in a step
  # that reads few observations or none)
  run <- if (isTRUE(st$compile) || loop_work(code, max(st$rows, 1)) >= fast_rows) {
    code <- compiler::compile(hoisted, env = env)
    function() eval(code, env)
  } else if (!identical(hoisted, code)) {
    function() eval(hoisted, env)
  } else {
    function() loop
  }
  tryCatch(run(), sasonr_stop = function(e) sas_rt_iter_end(st, "stop"))
  invisible()
}

# An estimate of how often the statements of the loop `code` run: `rows`
# times the iterations of the nested DO loops whose TO and BY values are
# constants (|TO / BY|, also for a for loop over sas_do_seq(); a loop with
# other bounds, DO WHILE and DO UNTIL count once).  The largest product over
# the nested loops.
loop_work <- function(code, rows) {
  rows * loop_work_of(code)
}
loop_work_of <- function(e, prev = NULL) {
  if (!is.call(e)) {
    return(1)
  }
  if (identical(e[[1]], quote(`while`)) && length(e) == 3L) {
    return(do_iterations(e[[2]], prev) * loop_work_of(e[[3]]))
  }
  if (identical(e[[1]], quote(`for`)) && length(e) == 4L) {
    return(do_for_iterations(e[[3]], prev) * loop_work_of(e[[4]]))
  }
  m <- 1
  before <- NULL
  for (a in as.list(e)[-1L]) {
    if (is.call(a)) {
      m <- max(m, loop_work_of(a, before))
    }
    before <- a
  }
  m
}
# The iterations of a DO loop whose test is `cond`
# (sas_rt_do_test(i, to, by) with constant TO and BY): |TO / BY|, or with a
# constant start (`prev`, the statement just before the loop assigns it to the
# index) (TO - FROM) / BY + 1, 0 when the loop runs zero times; 1 otherwise.
do_iterations <- function(cond, prev = NULL) {
  if (
    is.call(cond) &&
      identical(cond[[1]], quote(sas_rt_do_test)) &&
      length(cond) == 4L
  ) {
    to <- cond[[3]]
    by <- cond[[4]]
    if (
      is.numeric(to) &&
        is.numeric(by) &&
        length(to) == 1L &&
        length(by) == 1L &&
        is.finite(to) &&
        is.finite(by) &&
        by != 0
    ) {
      if (
        is.call(prev) &&
          (identical(prev[[1]], quote(`<-`)) || identical(prev[[1]], quote(`=`))) &&
          length(prev) == 3L &&
          identical(prev[[2]], cond[[2]]) &&
          is.numeric(prev[[3]]) &&
          length(prev[[3]]) == 1L &&
          is.finite(prev[[3]])
      ) {
        k <- (to - prev[[3]]) / by
        return(if (k < 0) 0 else floor(k) + 1)
      }
      return(max(1, abs(to / by)))
    }
  }
  1
}

# The iterations of a `for (v in .seq)` loop whose preceding statement
# assigns `.seq <- sas_do_seq(from, to, by)` with constant bounds; 1
# otherwise (the sequence is not constant or its shape is not ours).
do_for_iterations <- function(seq, prev = NULL) {
  if (
    is.symbol(seq) &&
      is.call(prev) &&
      (identical(prev[[1]], quote(`<-`)) || identical(prev[[1]], quote(`=`))) &&
      length(prev) == 3L &&
      identical(prev[[2]], seq) &&
      is.call(prev[[3]]) &&
      identical(prev[[3]][[1]], quote(sas_do_seq))
  ) {
    args <- as.list(prev[[3]])[-1L]
    if (length(args) < 2L) {
      return(1)
    }
    from <- args[[1]]
    to <- args[[2]]
    by <- if (length(args) >= 3L) args[[3]] else 1
    num <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
    if (num(from) && num(to) && num(by) && by != 0) {
      k <- (to - from) / by
      return(if (k < 0) 0 else floor(k) + 1)
    }
  }
  1
}

#' Begin an iteration: reset values, `_N_` and `_ERROR_`
#'
#' Returns "ok", the status of the iteration until a DELETE, RETURN or
#' subsetting IF changes it. A second argument (the PDV that the code of
#' earlier versions passed) stops with a message that asks to write the
#' script again with [sas_script()].
#' @export
#' @keywords internal
sas_rt_iter_begin <- function(st, ...) {
  if (...length()) {
    old_script()
  }
  n <- st$n + 1L
  st$n <- n
  for (r in st$readers) {
    r$read <- FALSE
  }
  pdv <- st$pdv
  if (length(st$reset)) {
    list2env(st$reset, envir = pdv)
  }
  map <- st$n_map
  pdv$`_n_` <- if (is.null(map) || n > length(map)) n else map[[n]]
  pdv$`_error_` <- 0
  "ok"
}

#' End an iteration
#'
#' `status`: how it ended ("ok", "return", "delete" or "stop"). The pending
#' data errors go to `_ERROR_` and the log, the PDV dump is written when
#' `_ERROR_` is set, a record held by a trailing `@` is released, and with
#' `output` (the implicit OUTPUT of a step without OUTPUT statements) the
#' observation is written unless the iteration was deleted or stopped.
#' Returns whether the step ends here: after a STOP (or the end of a reader's
#' input), after the one iteration of a step without readers, and after an
#' iteration that ran no reader (the looping NOTE, sas_rt_loop_unread();
#' the step state's `why`: the reason this case is not supported, if it is not).
#' @export
#' @keywords internal
sas_rt_iter_end <- function(st, status = "ok", output = FALSE) {
  pdv <- st$pdv
  # the flags first: a data error or a NOTE pending, `_ERROR_` set
  rt <- .active$rt
  if (!is.null(rt) && (rt$err || length(rt$notes))) {
    sas_rt_err_sync(pdv, st$env)
  }
  err <- pdv$`_error_`
  if (is.null(err) || is.na(err) || err != 0) {
    if (!is.null(st$lazy)) {
      hoist_lazy_fill(st, pdv)
    }
    log_buffer_lines(st$env, sas_rt_iter_dump(pdv, st, st$inf))
  }
  if (!is.null(st$inf)) {
    sas_rt_input_iter_end(st$inf)
  }
  if (output && (status == "ok" || status == "return") && !update_holds(st$readers)) {
    for (b in st$bufs) {
      out_write(b, pdv)
    }
  }
  if (status == "stop") {
    return(TRUE)
  }
  readers <- st$readers
  if (!length(readers)) {
    return(TRUE)
  }
  for (r in readers) {
    if (r$read) {
      return(FALSE)
    }
  }
  sas_rt_loop_unread(st$why)
  TRUE
}

# Does an UPDATE reader hold back the implicit OUTPUT of this iteration (not
# the last iteration of its BY group)?
update_holds <- function(readers) {
  for (r in readers) {
    if (isTRUE(r$hold)) {
      return(TRUE)
    }
  }
  FALSE
}

#' Write the PDV to output data sets `k` (OUTPUT; all of them by default)
#' @export
#' @keywords internal
sas_rt_write_pdv <- function(st, pdv, k = NULL) {
  bufs <- st$bufs
  if (is.null(k)) {
    for (b in bufs) {
      out_write(b, pdv)
    }
  } else {
    for (j in k) {
      out_write(bufs[[j]], pdv)
    }
  }
  invisible()
}

out_write <- function(b, pdv) {
  n <- b$n + 1L
  if (n > b$cap) {
    cols <- b$cols
    b$cols <- NULL
    b$cap <- 2L * b$cap
    for (i in seq_along(cols)) {
      length(cols[[i]]) <- b$cap
    }
    b$cols <- cols
    if (is.null(b$fast) && b$cap >= fast_rows) {
      b$fast <- out_writer(b)
    }
  }
  fast <- b$fast
  if (!is.null(fast)) {
    fast(pdv, n)
    b$n <- n
    return(invisible())
  }
  # the columns leave the buffer while they are written, so that each one
  # is changed in place
  cols <- b$cols
  b$cols <- NULL
  vars <- b$vars
  chr <- b$chr
  for (i in seq_along(vars)) {
    v <- pdv[[vars[[i]]]]
    if (chr[[i]] && !is.character(v)) {
      out_type_error(b, vars[[i]], cols)
    }
    cols[[i]][[n]] <- v
  }
  b$cols <- cols
  b$n <- n
  invisible()
}

#' The observations written to output data set `k`, as a tibble
#' @export
#' @keywords internal
sas_rt_step_output <- function(st, k) {
  b <- st$bufs[[k]]
  n <- b$n
  cols <- lapply(b$cols, function(x) {
    length(x) <- n
    x
  })
  types <- b$types
  names(cols) <- b$vars
  if (!is.null(b$gather)) {
    # lazy variables (rowstep_hoist.R): their values from the input columns
    cols <- hoist_gather(b, cols)
    types <- b$gather$types
  }
  bad <- vapply(cols, typeof, "", USE.NAMES = FALSE) != types
  if (any(bad)) {
    abort_runtime(paste0("a value of another type than the variable ", names(cols)[bad][1]))
  }
  # a data set without variables still has its observations (KEEP= of a
  # variable the step does not have)
  tibble::as_tibble(cols, .rows = n)
}

# Readers of a row-by-row step (spec 01 §4.3): one per SET, MERGE or UPDATE
# statement, an environment with the columns of its input, the position and
# whether the reader ran in the current iteration (`read`; the INFILE stream
# of INPUT has the same flag).

# Copy observation `p` of the columns `cols` (named `vars`) into the PDV.
read_obs <- function(pdv, cols, vars, p) {
  for (j in seq_along(vars)) {
    pdv[[vars[[j]]]] <- cols[[j]][[p]]
  }
  invisible()
}

#' A SET statement's reader over the observations of `df`
#'
#' `notes`: the read NOTE entries of its data sets (all of them by default);
#' `ahead`: the reader reads one observation ahead (SET with BY).
#' @export
#' @keywords internal
sas_rt_set_reader <- function(df, notes = NULL, ahead = FALSE) {
  r <- new.env(parent = emptyenv())
  r$kind <- "set"
  r$cols <- unname(as.list(df))
  r$vars <- names(df)
  r$n <- nrow(df)
  r$p <- 0L
  r$notes <- notes
  r$ahead <- ahead
  r$read <- FALSE
  r$fast <- if (r$n >= fast_rows) obs_reader(r$cols, r$vars)
  r
}

#' Execute a SET (or UPDATE) statement: the next observation into the PDV
#' (the step stops after the last one)
#' @export
#' @keywords internal
sas_rt_set_next <- function(r, pdv) {
  p <- r$p + 1L
  r$p <- p
  if (p > r$n) {
    sas_rt_stop_step()
  }
  if (is.null(r$rows)) {
    if (is.null(r$fast)) read_obs(pdv, r$cols, r$vars, p) else r$fast(pdv, p)
  } else {
    pdv_set(pdv, r$rows[[p]])
    # UPDATE: the implicit OUTPUT writes only the last iteration of a BY group
    if (!is.null(r$wr)) r$hold <- !r$wr[[p]]
  }
  r$read <- TRUE
  invisible(pdv)
}

#' Execute a SET statement with POINT=: observation `k` into the PDV
#'
#' An invalid observation number (missing, not an integer, out of range)
#' sets `_ERROR_` and leaves the PDV. A POINT= reader writes no
#' NOTE about the observations it read.
#' @export
#' @keywords internal
sas_rt_set_point <- function(r, pdv, k) {
  r$point <- TRUE
  r$read <- TRUE
  if (length(k) != 1L || is.na(k) || k != trunc(k) || k < 1 || k > r$n) {
    rt_error()
    return(invisible(pdv))
  }
  if (is.null(r$fast)) {
    read_obs(pdv, r$cols, r$vars, as.integer(k))
  } else {
    r$fast(pdv, as.integer(k))
  }
  invisible(pdv)
}

#' A MERGE statement's reader: the match-merge plan of the data sets `dfs`
#'
#' `reset`: the values its variables take at the start of a BY group;
#' `check`: the line of a MERGE that may stop before its last observation
#' (its read counts are known only when it read all of them).
#' @export
#' @keywords internal
sas_rt_merge_reader <- function(
  dfs,
  by,
  descending,
  reset,
  in_vars = rep(NA_character_, length(dfs)),
  check = NULL,
  notes = NULL
) {
  r <- new.env(parent = emptyenv())
  r$kind <- "merge"
  r$cols <- lapply(dfs, function(df) unname(as.list(df)))
  r$names <- lapply(dfs, names)
  # without BY: one-to-one, the n-th observation of each data set
  r$noby <- !length(by)
  r$vars <- lapply(dfs, function(df) setdiff(names(df), ".obs"))
  r$notes <- notes
  plan <- if (r$noby) merge_plan_noby(dfs) else sas_rt_merge_plan(dfs, by, descending)
  r$n <- nrow(plan)
  r$new <- plan$.new
  r$obs <- lapply(seq_along(dfs), function(j) plan[[paste0(".r", j)]])
  r$ins <- lapply(seq_along(dfs), function(j) plan[[paste0(".in", j)]])
  r$flags <- lapply(
    stats::setNames(nm = paste0(rep(c("first.", "last."), each = length(by)), by)),
    function(f) plan[[f]]
  )
  r$p <- 0L
  r$by <- by
  r$reset <- reset
  r$in_vars <- in_vars
  r$check <- check
  r$read <- FALSE
  r$fast <- lapply(seq_along(dfs), function(j) {
    if (nrow(dfs[[j]]) >= fast_rows) obs_reader(r$cols[[j]], r$names[[j]])
  })
  r
}

# The observation plan of a one-to-one MERGE (no BY): row p takes the p-th
# observation of each data set that has one.
merge_plan_noby <- function(dfs) {
  n <- vapply(dfs, nrow, 1L)
  m <- max(c(0L, n))
  p <- seq_len(m)
  plan <- list(.new = p == 1L)
  for (j in seq_along(dfs)) {
    plan[[paste0(".r", j)]] <- ifelse(p <= n[j], p, NA_integer_)
    plan[[paste0(".in", j)]] <- as.numeric(p <= n[j])
  }
  tibble::as_tibble(plan)
}

#' Execute a MERGE statement (`end`: its END= variable)
#' @export
#' @keywords internal
sas_rt_merge_next <- function(r, pdv, end = NULL) {
  p <- r$p + 1L
  r$p <- p
  if (p > r$n) {
    sas_rt_stop_step()
  }
  # at the start of a BY group its variables are missing; each data set that
  # has an observation in this row writes its variables (a later one wins)
  if (r$new[[p]]) {
    pdv_set(pdv, r$reset)
  }
  in_vars <- r$in_vars
  for (j in seq_along(r$cols)) {
    i <- r$obs[[j]][[p]]
    if (!is.na(i)) {
      if (is.null(r$fast[[j]])) read_obs(pdv, r$cols[[j]], r$names[[j]], i) else r$fast[[j]](pdv, i)
    }
    if (!is.na(in_vars[j])) pdv[[in_vars[j]]] <- r$ins[[j]][[p]]
  }
  for (f in names(r$flags)) {
    pdv[[f]] <- r$flags[[f]][[p]]
  }
  if (r$noby) {
    # a data set whose observations are all read: its variables are missing
    gone <- which(vapply(r$obs, function(x) is.na(x[[p]]), NA))
    for (j in gone) {
      shared <- intersect(r$vars[[j]], unlist(r$vars[-gone]))
      if (length(shared)) {
        abort_unsupported(
          paste0(
            "a MERGE without BY where the variable ",
            toupper(shared[1]),
            " of a data set whose observations are all read is also in another one"
          ),
          r$check
        )
      }
      pdv_set(pdv, r$reset[r$vars[[j]]])
    }
  }
  if (!is.null(end)) {
    pdv[[end]] <- as.numeric(p == r$n)
  }
  r$read <- TRUE
  invisible(pdv)
}

#' End a row-by-row step: the read NOTE counts of its readers
#' @export
#' @keywords internal
sas_rt_step_end <- function(st) {
  for (r in st$readers) {
    if (identical(r$kind, "set")) {
      sas_reads_consumed(if (isTRUE(r$point)) 0 else r$p, r$notes, r$ahead)
    }
    # an UPDATE reads all its observations when the step reaches its end
    if (identical(r$kind, "update") && r$p < r$n) {
      abort_unsupported(
        "an UPDATE step that stops before its last observation (the counts of its read NOTEs)",
        r$line
      )
    }
    if (identical(r$kind, "merge") && !is.null(r$check)) {
      # a one-to-one MERGE of one data set that stopped early has read one
      # observation ahead
      if (isTRUE(r$noby) && length(r$cols) == 1L && r$p < r$n) {
        sas_reads_consumed(r$p, r$notes, ahead = TRUE)
      } else {
        sas_merge_consumed(r$p, r$n, r$check)
      }
    }
  }
  invisible()
}

# The observations of a data frame as a list of named lists.
df_rows <- function(df) {
  cols <- as.list(df)
  lapply(seq_len(nrow(df)), function(i) lapply(cols, `[[`, i))
}

#' An UPDATE statement's reader: the observations of the step
#'
#' One DATA step iteration per transaction observation: the first one of a BY
#' group is applied to the group's first master observation, each later one
#' to the result of the one before; a BY group without transactions is one
#' iteration of its master observation, a BY group only in the transaction
#' data set starts from missing values. The implicit OUTPUT writes only the
#' last iteration of a BY group (`r$hold` is set on the others); an OUTPUT
#' statement writes every iteration. The group's other master observations
#' follow unchanged, one iteration each (`strict_dups`: fail loud instead).
#' A missing value in a transaction does not replace a value (`missing =
#' TRUE`: UPDATEMODE=NOMISSINGCHECK, it does); the special missing values
#' .A-.Z do; `._` is not supported. The FIRST. and LAST. flags of the BY
#' variables follow the iterations.
#' @export
#' @keywords internal
sas_rt_update_reader <- function(
  dfs,
  by,
  descending,
  missing = FALSE,
  strict_dups = FALSE,
  line = NULL
) {
  plan <- sas_rt_merge_plan(dfs, by, descending)
  rows_m <- df_rows(dfs[[1]])
  rows_t <- df_rows(dfs[[2]])
  vars <- setdiff(union(names(dfs[[1]]), names(dfs[[2]])), ".obs")
  proto <- lapply(stats::setNames(vars, vars), function(v) {
    x <- if (v %in% names(dfs[[1]])) dfs[[1]][[v]] else dfs[[2]][[v]]
    if (is.character(x)) strrep(" ", max(1L, nchar(x[1] %||% " ", "bytes"))) else NA_real_
  })
  apply_trans <- function(cur, t) {
    for (v in names(t)) {
      x <- t[[v]]
      if (!missing) {
        if (is.character(x) && !nzchar(trimws(x))) {
          next
        }
        if (is.numeric(x) && is.na(x)) {
          code <- sas_miss_code(x)
          if (identical(code, 1L)) {
            next
          }
          if (identical(code, 0L)) {
            abort_unsupported("UPDATE with the special missing value ._ in a transaction", line)
          }
        }
      }
      cur[[v]] <- x
    }
    cur
  }
  grp <- cumsum(plan$.new)
  groups <- unique(grp)
  # per BY group: its iterations (a list of rows) and which one is written by
  # the implicit OUTPUT
  out <- vector("list", length(groups))
  wr <- vector("list", length(groups))
  for (gi in seq_along(groups)) {
    sub <- plan[grp == groups[gi], ]
    mi <- stats::na.omit(sub$.r1)
    ti <- stats::na.omit(sub$.r2)
    cur <- if (length(mi)) utils::modifyList(proto, rows_m[[mi[1]]]) else proto
    its <- vector("list", max(1L, length(ti)))
    if (!length(ti)) {
      its[[1L]] <- cur
    }
    for (j in seq_along(ti)) {
      cur <- apply_trans(cur, rows_t[[ti[j]]])
      its[[j]] <- cur
    }
    w <- c(rep(FALSE, length(its) - 1L), TRUE)
    if (length(mi) > 1L) {
      if (strict_dups) {
        abort_unsupported(
          "UPDATE with duplicate BY values in the master data set and an OUTPUT statement or FIRST./LAST. variables",
          line
        )
      }
      its <- c(its, lapply(mi[-1], function(j) utils::modifyList(proto, rows_m[[j]])))
      w <- c(w, rep(TRUE, length(mi) - 1L))
    }
    out[[gi]] <- its
    wr[[gi]] <- w
  }
  rows <- unlist(out, recursive = FALSE)
  if (is.null(rows)) {
    rows <- list()
  }
  n <- length(rows)
  # FIRST. and LAST. of each BY variable over the iterations
  if (n && length(by)) {
    chg <- rep(FALSE, n)
    for (k in seq_along(by)) {
      key <- vctrs::list_unchop(lapply(rows, `[[`, by[k]))
      chg <- chg | c(TRUE, !vctrs::vec_equal(key[-1], key[-n], na_equal = TRUE))
      chg_next <- c(chg[-1], TRUE)
      fl <- as.numeric(chg)
      ll <- as.numeric(chg_next)
      for (i in seq_len(n)) {
        rows[[i]][[paste0("first.", by[k])]] <- fl[i]
        rows[[i]][[paste0("last.", by[k])]] <- ll[i]
      }
    }
  }
  r <- new.env(parent = emptyenv())
  r$kind <- "update"
  r$rows <- rows
  r$wr <- unlist(wr) %||% logical()
  r$hold <- FALSE
  r$n <- n
  r$p <- 0L
  r$read <- FALSE
  r$line <- line
  r
}

#' The END= value of an UPDATE reader: its last observation was read
#' @export
#' @keywords internal
sas_rt_update_at_end <- function(r) as.numeric(r$p == r$n)

# The helpers the row-by-row code of earlier sasonr versions called: a script
# that sas_script() wrote then stops with a clear message.
old_script <- function() {
  sasonr_abort(
    "This script was written by an earlier sasonr version; write it again with sas_script().",
    "sasonr_old_script"
  )
}

#' The rows a vectorised step processes before a STOP statement
#'
#' `df |> sas_rt_stop_cut(guard)` stands where the STOP statement stands in
#' the pipeline (right after the reading, see `stop_cut_at()`): the first row
#' where the guard column is TRUE (the first row without one) is the row
#' that executes STOP. The step read the rows up to and including it (the
#' observation counts of the read NOTEs), but that row and the rows after it
#' run no further statement and are not written. Without such a row `df` is
#' returned unchanged.
#' @param df The data of the step at the STOP statement.
#' @param guard NULL or the name of the logical guard column.
#' @export
#' @keywords internal
sas_rt_stop_cut <- function(df, guard = NULL) {
  n <- vctrs::vec_size(df)
  at <- if (is.null(guard)) {
    if (n > 0L) 1L else NA_integer_
  } else {
    which(df[[guard]] %in% TRUE)[1L]
  }
  if (is.na(at)) {
    return(df)
  }
  sas_reads_consumed(at)
  vctrs::vec_slice(df, seq_len(at - 1L))
}
