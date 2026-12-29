# Level classification (L1 / L2 / L3) for an analysed DATA step.
#
# A step is compiled to vectorised dplyr code only when the analysis can show
# the result equals row-by-row execution; otherwise it falls back to L3.

decl_stmts <- c(
  "length",
  "retain",
  "array",
  "format",
  "label",
  "keep",
  "drop",
  "rename",
  "by",
  "where",
  "null",
  "datalines",
  "informat",
  "attrib",
  "infile",
  "file"
)

is_decl <- function(s) s$stmt %in% decl_stmts
is_inert <- function(s) is_decl(s) || s$stmt == "put"

expr_children <- function(e) {
  switch(
    e$node,
    unary = list(e$arg),
    binary = ,
    compare = list(e$lhs, e$rhs),
    chain = e$args,
    "in" = ,
    is_missing = list(e$lhs),
    between = list(e$lhs, e$lo, e$hi),
    contains = ,
    like = list(e$lhs, e$rhs),
    call = Filter(function(a) a$node != "of", e$args),
    array_ref = e$index,
    method = lapply(e$args, `[[`, "value"),
    list()
  )
}

walk_expr <- function(e, f) {
  # pre-order on an explicit stack (children pushed last to first), so that
  # long and deeply nested expressions do not recurse once per level
  stack <- list(e)
  top <- 1L
  while (top > 0L) {
    x <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (is.null(x)) {
      next
    }
    f(x)
    ch <- expr_children(x)
    k <- length(ch)
    if (k) {
      if (top + k > length(stack)) {
        length(stack) <- 2L * (top + k)
      }
      stack[top + seq_len(k)] <- rev(ch)
      top <- top + k
    }
  }
  invisible()
}

expr_reads <- function(e) {
  out <- character()
  walk_expr(e, function(x) {
    if (x$node == "var") {
      out <<- c(out, x$name)
    }
    if (x$node == "call") {
      for (a in x$args) {
        if (a$node == "of") out <<- c(out, a$vars)
      }
    }
  })
  out
}

stmt_exprs <- function(s) {
  switch(
    s$stmt,
    assign = list(s$target, s$value),
    sum = list(s$target, s$value),
    substr_assign = list(s$pos, s$len, s$value),
    "if" = list(s$cond),
    subset_if = ,
    where = list(s$cond),
    do = c(list(s$from, s$to, s$by, s$cond, s$while_until$cond), s$values),
    select = c(
      list(s$expr),
      vctrs::list_unchop(lapply(s$whens, `[[`, "values"), ptype = list(), name_spec = rlang::zap())
    ),
    put = c(
      lapply(Filter(function(it) it$kind %in% c("value", "named"), s$items), function(it) {
        list(node = "var", name = it$name)
      }),
      lapply(Filter(function(it) it$kind == "ptr" && !is.null(it$v), s$items), `[[`, "v")
    ),
    call = s$args,
    declare = lapply(s$args, `[[`, "value"),
    method = list(s$call),
    hlookup = lapply(
      if (isTRUE(s$explicit)) s$uses else c(s$keys, if (!isTRUE(s$missing)) s$data),
      function(v) list(node = "var", name = v)
    ),
    list()
  )
}

stmt_children <- function(s) {
  switch(
    s$stmt,
    "if" = Filter(Negate(is.null), list(s$then, s[["else"]])),
    do = s$body,
    select = Filter(Negate(is.null), c(lapply(s$whens, `[[`, "body"), list(s$otherwise))),
    list()
  )
}

# Does a statement of `ss`, or of the blocks below them (stmt_children()),
# satisfy `pred`?  On an explicit stack (deeply nested blocks).
stmt_any <- function(ss, pred) {
  stack <- rev(ss)
  top <- length(stack)
  while (top > 0L) {
    s <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (pred(s)) {
      return(TRUE)
    }
    ch <- stmt_children(s)
    k <- length(ch)
    if (k) {
      if (top + k > length(stack)) {
        length(stack) <- 2L * (top + k)
      }
      stack[top + seq_len(k)] <- rev(ch)
      top <- top + k
    }
  }
  FALSE
}

# The values of f(x) for statement `s` and the statements in its blocks, in
# pre-order (a statement before those in its blocks), combined with
# vctrs::list_unchop(); on an explicit stack.
stmt_collect <- function(s, f, ptype = character()) {
  stmts_collect(list(s), f, ptype)
}

# stmt_collect() over the statements `ss` in order, in one walk: the same
# values as combining stmt_collect() of each statement.
stmts_collect <- function(ss, f, ptype = character()) {
  out <- list()
  stack <- rev(ss)
  top <- length(stack)
  while (top > 0L) {
    x <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    out[length(out) + 1L] <- list(f(x))
    ch <- stmt_children(x)
    k <- length(ch)
    if (k) {
      if (top + k > length(stack)) {
        length(stack) <- 2L * (top + k)
      }
      stack[top + seq_len(k)] <- rev(ch)
      top <- top + k
    }
  }
  vctrs::list_unchop(out, ptype = ptype, name_spec = rlang::zap())
}

stmt_reads <- function(s) {
  stmt_collect(s, function(x) {
    vctrs::list_unchop(
      lapply(Filter(Negate(is.null), stmt_exprs(x)), expr_reads),
      ptype = character(),
      name_spec = rlang::zap()
    )
  })
}

stmt_assigns <- function(s) stmt_collect(s, stmt_assigns_own)

stmt_assigns_own <- function(s) {
  switch(
    s$stmt,
    assign = if (s$target$node == "var") s$target$name,
    sum = s$target$name,
    do = s$var,
    call = vctrs::list_unchop(
      lapply(s$targets, function(t) if (t$node == "var") t$name),
      ptype = character(),
      name_spec = rlang::zap()
    ),
    hlookup = c(s$rc, s$data, s$may),
    NULL
  )
}

is_flag_output <- function(s) {
  is_cond_output(s) &&
    s$cond$node == "var" &&
    (startsWith(s$cond$name, "first.") || startsWith(s$cond$name, "last."))
}

# `if c then output;` (no ELSE, no data set names)
is_cond_output <- function(s) {
  s$stmt == "if" &&
    is.null(s[["else"]]) &&
    s$then$stmt == "output" &&
    length(s$then$targets) == 0
}

# The output data sets of the OUTPUT statements of the step: TRUE when every
# OUTPUT statement names only data sets of the DATA statement (or none) and
# none stands in an iterative DO loop. The vectorised step
# then writes, for each output data set, the rows of the OUTPUT statements
# that name it (or name none) where they stand (sas_data_output()); without an
# OUTPUT statement every output data set takes every row (implicit OUTPUT).
output_route_ok <- function(an) {
  names <- vapply(an$dsir$slots$outputs, `[[`, "", "name")
  is_output <- function(x) identical(x$stmt, "output")
  !stmt_any(an$stmts, function(x) {
    (is_output(x) && !all(x$targets %in% names)) ||
      (identical(x$stmt, "do") && !identical(x$kind, "block") && stmt_any(x$body, is_output))
  })
}

# STOP as a row cut: the position in `an$stmts` of the only
# STOP statement when it is `stop;` or `if c then stop;` (no ELSE) at the top
# of a step without a reading statement (one iteration), or right after
# the only reader, a SET without BY, END=, POINT=, NOBS= or KEY=, and `c`
# reads only variables of the input data sets and _N_ through comparisons and
# logical operators (nothing that can write a NOTE). The row that executes
# STOP is then the first row where `c` is true, known from the input alone:
# the rows before it run the whole step, it runs nothing after the SET, and
# the rows after it are not read (sas_rt_stop_cut()). NULL otherwise.
stop_cut_at <- function(an) {
  stmts <- an$stmts
  is_stop <- function(x) identical(x$stmt, "stop")
  has <- vapply(stmts, function(s) stmt_any(list(s), is_stop), NA)
  if (sum(has) != 1L || length(an$readers) > 1L) {
    return(NULL)
  }
  j <- which(has)
  s <- stmts[[j]]
  cond <- NULL
  if (identical(s$stmt, "if") && is.null(s[["else"]]) && is_stop(s$then)) {
    cond <- s$cond
  } else if (!is_stop(s)) {
    return(NULL)
  }
  # a step without a reading statement runs one iteration: the statements
  # before the STOP ran on the only row, wherever the STOP stands
  if (!length(an$readers)) {
    return(j)
  }
  rd <- an$readers[[1]]
  if (
    !identical(rd$stmt, "set") ||
      !is.null(an$by) ||
      !is.null(rd$end) ||
      !is.null(rd$point) ||
      !is.null(rd$nobs) ||
      !is.null(rd$key)
  ) {
    return(NULL)
  }
  exec <- which(!vapply(stmts, is_decl, NA))
  if (length(exec) < 2L || !identical(stmts[[exec[1]]]$stmt, "set") || exec[2] != j) {
    return(NULL)
  }
  if (!is.null(cond)) {
    ok <- TRUE
    walk_expr(cond, function(x) {
      plain <- x$node %in%
        c("var", "num", "str", "missing", "compare") ||
        (x$node == "binary" && x$op %in% c("and", "or", cmp_ops)) ||
        (x$node == "unary" && identical(x$op, "not"))
      if (!plain) ok <<- FALSE
    })
    ins <- vctrs::list_unchop(
      lapply(rd$datasets, `[[`, "out_names"),
      ptype = character(),
      name_spec = rlang::zap()
    )
    if (!ok || !all(expr_reads(cond) %in% c(ins, "_n_"))) {
      return(NULL)
    }
  }
  j
}

is_reset <- function(s, v) {
  s$stmt == "if" &&
    is.null(s[["else"]]) &&
    s$cond$node == "var" &&
    startsWith(s$cond$name, "first.") &&
    s$then$stmt == "assign" &&
    s$then$target$node == "var" &&
    s$then$target$name == v &&
    s$then$value$node %in% c("num", "missing")
}

classify_step <- function(an) {
  sc <- new.env(parent = emptyenv())
  sc$l3 <- character()
  sc$l2 <- character()
  sc$has_array <- FALSE
  sc$sums <- list()
  sc$const_assigns <- list()
  sc$seq <- 0L
  sc$outputs <- list()
  sc$filters <- integer()
  # the conditions of the IF and SELECT statements around the statement
  # being scanned (sum statements record them)
  sc$conds <- list()
  sc$in_loop <- FALSE
  # the conditions around each LAG/DIF call under IF
  sc$cond_lags <- list()
  add3 <- function(r) sc$l3 <- union(sc$l3, r)
  add2 <- function(r) sc$l2 <- union(sc$l2, r)

  # `when`: the SELECT expression or a WHEN value (evaluated in turn until
  # one matches)
  check_expr <- function(e, guarded, when = FALSE) {
    walk_expr(e, function(x) {
      if (x$node == "call" && !is.null(x$lag)) {
        if (!guarded && !when) {
          add2("unconditional LAG/DIF")
        } else if (when || sc$in_loop) {
          add3("conditional LAG/DIF (queue updated only when executed)")
        } else {
          # decided after the scan, when the carried variables are known
          env_append(sc, "cond_lags", sc$conds)
        }
      }
      if (x$node == "array_ref" && !isTRUE(x$sas_array)) {
        add3("array references")
      }
    })
  }

  # The scan runs on ast_fold()'s explicit stack (deeply nested blocks): a
  # task is a block (scan_block()), a statement (scan_stmt()) or a WHEN clause;
  # the state a block changes (conditions, loop) is restored by `done`.
  scan_task <- function(x) {
    switch(
      x$t,
      block = scan_block(x$stmts, x$guarded, x$top, x$tail_ok),
      stmt = scan_stmt(x$s, x$guarded, x$ti, x$direct, x$tail_i),
      when = {
        for (v in x$w$values) {
          check_expr(v, TRUE, when = TRUE)
        }
        ast_open(list(stmt_task(x$w$body, TRUE, x$ti, FALSE, x$tail_i)), function(v) NULL)
      }
    )
  }
  stmt_task <- function(s, guarded, ti, direct, tail_i) {
    list(t = "stmt", s = s, guarded = guarded, ti = ti, direct = direct, tail_i = tail_i)
  }
  block_task <- function(stmts, guarded, top, tail_ok) {
    list(t = "block", stmts = stmts, guarded = guarded, top = top, tail_ok = tail_ok)
  }

  scan_block <- function(stmts, guarded, top, tail_ok) {
    n <- length(stmts)
    # rest_inert[i]: every statement after the i-th is inert (one pass from
    # the end instead of rescanning the rest for each statement)
    later <- vapply(stmts[-1L], is_inert, logical(1))
    rest_inert <- c(rev(cumsum(rev(!later)) == 0L), TRUE)
    kids <- lapply(seq_len(n), function(i) {
      stmt_task(stmts[[i]], guarded, top %||% i, is.null(top), tail_ok && rest_inert[i])
    })
    ast_open(kids, function(v) NULL)
  }

  scan_stmt <- function(s, guarded, ti, direct, tail_i) {
    sc$seq <- sc$seq + 1L
    switch(
      s$stmt,
      assign = {
        if (s$target$node == "array_ref") {
          add3("array references")
        }
        check_expr(s$value, guarded)
        # a constant assigned to a variable (a candidate reset of a sum
        # statement's total), in statement order
        if (s$target$node == "var" && s$value$node %in% c("num", "missing")) {
          env_append(
            sc,
            "const_assigns",
            list(
              var = s$target$name,
              idx = ti,
              seq = sc$seq,
              stmt = s,
              conds = sc$conds,
              in_loop = sc$in_loop
            )
          )
        }
      },
      sum = {
        add2("sum statement (RETAIN + accumulate)")
        check_expr(s$value, guarded)
        sc$sums <- c(
          sc$sums,
          list(list(
            var = s$target$name,
            idx = ti,
            seq = sc$seq,
            stmt = s,
            nested = guarded || !direct,
            conds = sc$conds
          ))
        )
      },
      "if" = {
        if (is_flag_output(s)) {
          sc$outputs <- c(
            sc$outputs,
            list(list(idx = ti, ok = direct && !guarded && tail_i, cond = s$cond$name))
          )
          return(invisible())
        }
        # `if c then output;` at the end of the step: a filter on c (P1-13)
        if (is_cond_output(s)) {
          check_expr(s$cond, guarded)
          sc$outputs <- c(
            sc$outputs,
            list(list(
              idx = ti,
              ok = direct && !guarded && tail_i,
              cond = ".out",
              expr = s$cond
            ))
          )
          return(invisible())
        }
        check_expr(s$cond, guarded)
        old_conds <- sc$conds
        sc$conds <- c(sc$conds, list(s$cond))
        kids <- list(stmt_task(s$then, TRUE, ti, FALSE, tail_i))
        if (!is.null(s[["else"]])) {
          kids <- c(kids, list(stmt_task(s[["else"]], TRUE, ti, FALSE, tail_i)))
        }
        return(ast_open(kids, function(v) {
          sc$conds <- old_conds
          NULL
        }))
      },
      subset_if = {
        check_expr(s$cond, guarded)
        sc$filters <- c(sc$filters, ti)
      },
      delete = sc$filters <- c(sc$filters, ti),
      do = {
        if (s$kind == "block") {
          return(scan_block(s$body, guarded, ti, tail_i))
        } else {
          add3("iterative DO loop")
          old_loop <- sc$in_loop
          sc$in_loop <- TRUE
          return(ast_open(list(block_task(s$body, TRUE, ti, FALSE)), function(v) {
            sc$in_loop <- old_loop
            NULL
          }))
        }
      },
      select = {
        if (!s$has_otherwise) {
          add3("SELECT without OTHERWISE (runtime error semantics)")
        }
        check_expr(s$expr, guarded, when = guarded)
        old_conds <- sc$conds
        sc$conds <- c(
          sc$conds,
          list(s$expr),
          vctrs::list_unchop(
            lapply(s$whens, `[[`, "values"),
            ptype = list(),
            name_spec = rlang::zap()
          )
        )
        kids <- lapply(s$whens, function(w) list(t = "when", w = w, ti = ti, tail_i = tail_i))
        if (!is.null(s$otherwise)) {
          kids <- c(kids, list(stmt_task(s$otherwise, TRUE, ti, FALSE, tail_i)))
        }
        return(ast_open(kids, function(v) {
          sc$conds <- old_conds
          NULL
        }))
      },
      leave = ,
      continue = add3("LEAVE/CONTINUE"),
      output = {
        ok <- direct && !guarded && tail_i && length(s$targets) == 0
        sc$outputs <- c(
          sc$outputs,
          list(list(idx = ti, ok = ok, cond = NULL, targets = s$targets))
        )
      },
      put = if (!tail_i) sc$put_mid <- TRUE,
      call = add3("CALL routine"),
      stop = if (isTRUE(sc$stop_cut)) add2("STOP as a row cut") else add3("STOP statement"),
      "return" = add3("RETURN statement"),
      array = {
        sc$has_array <- TRUE
      },
      NULL
    )
    invisible()
  }

  stmts <- an$stmts
  step <- an$step
  readers <- an$readers
  if (length(readers) > 1) {
    add3("more than one SET/MERGE/INPUT statement")
  }
  if (length(an$objects)) {
    add3("component objects (DECLARE HASH)")
  }
  if (isTRUE(an$put_all)) {
    add3("PUT _ALL_")
  }
  if (isTRUE(an$has_point)) {
    add3("SET with POINT=")
    # without STOP (and without a reader that reaches the end of its input)
    # the step does not end
    seq_read <- any(vapply(
      readers,
      function(r) r$stmt %in% c("set", "merge", "update", "input") && is.null(r$point),
      NA
    ))
    has_stop <- function(ss) stmt_any(ss, function(x) identical(x$stmt, "stop"))
    if (!seq_read && !has_stop(an$stmts)) {
      abort_unsupported(
        "SET with POINT= in a step without a STOP statement (it would not end)",
        an$step$line
      )
    }
  }
  if (any(c("_error_") %in% an$uses)) {
    add3("_ERROR_ is referenced")
  }
  if (!is.null(an$infile) && !is.null(an$infile$opts$end)) {
    add3("INFILE END= variable")
  }
  n_ds <- sum(vapply(readers, function(r) r$stmt %in% c("set", "merge", "update"), logical(1)))
  if (n_ds > 1) {
    # each SET or MERGE statement has its own reader (row by row)
    ds_rd <- Filter(function(r) r$stmt %in% c("set", "merge", "update"), readers)
    merges <- Filter(function(r) r$stmt %in% c("merge", "update"), ds_rd)
    if (length(merges) > 1) {
      abort_unsupported("more than one MERGE or UPDATE statement in a step", merges[[2]]$line)
    }
    if (!is.null(an$dsir$slots$where$effective)) {
      abort_unsupported(
        "a WHERE statement in a step with several SET or MERGE statements",
        ds_rd[[2]]$line
      )
    }
  }
  if (length(readers) >= 1) {
    rd <- readers[[1]]
    if (
      any(vapply(readers, function(r) r$stmt == "input", logical(1))) &&
        is.null(an$datalines) &&
        is.null(an$infile)
    ) {
      abort_unsupported("INPUT without DATALINES or INFILE", rd$line)
    }
    if (rd$stmt == "input") {
      in_vars <- vapply(Filter(function(it) it$k == "var", rd$items), `[[`, "", "name")
      ptr_reads <- vctrs::list_unchop(
        lapply(Filter(function(it) !is.null(it$v), rd$items), function(it) expr_reads(it$v)),
        ptype = character(),
        name_spec = rlang::zap()
      )
      if (length(setdiff(ptr_reads, in_vars)) > 0) {
        add3("INPUT pointer depends on non-INPUT variables")
      }
    }
    if (rd$stmt == "update") {
      add3("UPDATE (row by row)")
    }
    if (rd$stmt %in% c("merge", "update")) {
      if (is.null(rd$by_spec)) {
        add3("MERGE without BY (one-to-one, row by row)")
      }
      for (r in merge_row_reasons(an)) {
        add3(r)
      }
    }
    exec_idx <- which(!vapply(stmts, is_decl, logical(1)))
    rdr_idx <- which(vapply(
      stmts,
      function(s) s$stmt %in% c("set", "merge", "update", "input"),
      logical(1)
    ))
    if (length(rdr_idx) == 0) {
      add3("SET/INPUT inside a block")
    } else if (rdr_idx[1] != exec_idx[1]) {
      why <- before_read_move(an)$why
      add3(paste0(
        "executable statements before SET/INPUT",
        if (!is.null(why)) paste0(" (", why, ")")
      ))
    }
    if (!is.null(rd$end)) {
      add2("END= variable")
    }
    if (!is.null(rd$nobs)) {
      add3("NOBS= variable")
    }
    if (rd$stmt == "set" && length(rd$datasets) > 1 && !is.null(an$by)) {
      add2("interleaving SET with BY")
    }
  }
  if (
    !is.null(an$dsir$slots$where$effective) &&
      (length(readers) == 0 || readers[[1]]$stmt == "input")
  ) {
    abort_syntax("WHERE statement requires SET or MERGE", step$line)
  }
  if (!is.null(an$by)) {
    add2("BY-group processing (FIRST./LAST.)")
  }

  sc$stop_cut <- !is.null(stop_cut_at(an))
  ast_fold(block_task(stmts, FALSE, NULL, TRUE), scan_task)
  if (
    isTRUE(sc$has_array) &&
      !isTRUE(an$unrolled) &&
      array_has_forced_ref(an$stmts)
  ) {
    add3("ARRAY statement")
  }

  skip_top <- integer()
  output_pattern <- NULL
  snap_outputs <- FALSE
  if (length(sc$outputs) > 0) {
    o <- sc$outputs[[1]]
    if (length(sc$outputs) == 1 && o$ok) {
      add2("OUTPUT at the end of the step")
      skip_top <- c(skip_top, o$idx)
      output_pattern <- list(cond = o$cond, expr = o$expr, idx = o$idx)
    } else if (output_route_ok(an)) {
      # several OUTPUT statements, or one that is not at the end, or OUTPUT
      # statements that name output data sets: each writes the output columns
      # as they are where it stands to the data sets it names (P1-13);
      # decided below, after the plans of the carried variables
      snap_outputs <- TRUE
    } else {
      add3("explicit OUTPUT")
    }
  }

  # Sum statements: vectorisable as (grouped) cumulative sums only when the
  # accumulator is not otherwise touched.
  sum_plan <- list()
  # the top-level statements that assign / read each variable, found once
  # (a scan of every statement per sum or retained variable took time n^2)
  var_index <- function(sets) {
    v <- unlist(sets, use.names = FALSE)
    if (!length(v)) {
      return(list())
    }
    lapply(split(rep(seq_along(sets), lengths(sets)), as.character(v)), unique)
  }
  assigns_at <- var_index(lapply(stmts, stmt_assigns))
  reads_at <- NULL
  assigned_in <- function(v) assigns_at[[v]] %||% integer()
  read_in <- function(v) {
    if (is.null(reads_at)) {
      reads_at <<- var_index(lapply(stmts, stmt_reads))
    }
    reads_at[[v]] %||% integer()
  }
  sum_vars <- vapply(sc$sums, `[[`, character(1), "var")
  # The one constant assignment to `v` that runs before the sum statement
  # `entry` (in statement order, outside DO loops) under conditions on values
  # of the current row only (no LAG/DIF, no carried variable), with a value
  # that is a number other than -0; else NULL.
  guarded_reset <- function(v, entry) {
    ca <- Filter(function(a) identical(a$var, v), sc$const_assigns)
    if (length(ca) != 1L) {
      return(NULL)
    }
    a <- ca[[1L]]
    if (a$seq >= entry$seq || isTRUE(a$in_loop) || a$idx > entry$idx) {
      return(NULL)
    }
    val <- const_value(a$stmt$value)
    if (!is.numeric(val) || is.na(val) || (val == 0 && 1 / val < 0)) {
      return(NULL)
    }
    carried <- union(sum_vars, an$retain_stmt_vars)
    row_only <- !any(vapply(
      a$conds,
      function(e) !is.null(e) && (has_lag_call(e) || any(expr_reads(e) %in% carried)),
      NA
    ))
    if (!row_only) {
      return(NULL)
    }
    list(idx = a$idx, value = val, stmt = a$stmt)
  }
  for (v in unique(sum_vars)) {
    entries <- sc$sums[sum_vars == v]
    if (length(entries) > 1) {
      add3("several sum statements on one variable")
      next
    }
    k <- entries[[1]]$idx
    # (a reset assigns v)
    cand <- assigned_in(v)
    reset <- cand[vapply(stmts[cand], is_reset, logical(1), v = v)]
    reset <- reset[reset < k]
    if (length(reset) > 1) {
      add3("several resets of a sum variable")
      next
    }
    # otherwise a reset under conditions on the current row (`if c then
    # v = 0;` before the sum statement, also in an earlier branch of its own
    # IF): the total restarts at the constant on the rows where it runs
    greset <- if (!length(reset)) guarded_reset(v, entries[[1]])
    before <- setdiff(seq_len(k - 1L), c(reset, greset$idx))
    assigned_elsewhere <- any(!assigned_in(v) %in% c(k, reset, greset$idx))
    if (!is.null(greset) && greset$idx < k) {
      rs_top <- stmts[[greset$idx]]
      assigned_elsewhere <- assigned_elsewhere ||
        sum(stmt_assigns(rs_top) == v) > 1L ||
        sum(stmt_reads(rs_top) == v) > 1L
    }
    read_before <- any(read_in(v) %in% before) ||
      v %in% expr_reads(entries[[1]]$stmt$value)
    from_input <- any(vapply(
      readers,
      function(r) {
        v %in%
          vctrs::list_unchop(
            lapply(r$datasets, `[[`, "out_names"),
            ptype = character(),
            name_spec = rlang::zap()
          )
      },
      logical(1)
    ))
    filtered_before <- any(sc$filters < k)
    # a sum statement inside IF/SELECT/DO blocks: the statement around it
    # neither reads nor assigns the variable elsewhere
    nested <- entries[[1]]$nested
    if (nested) {
      top <- stmts[[k]]
      own <- 1L + identical(greset$idx, k)
      assigned_elsewhere <- assigned_elsewhere || sum(stmt_assigns(top) == v) > own
      # (the targets count as reads: the sum statement's, the reset's)
      read_before <- read_before || sum(stmt_reads(top) == v) > own
    }
    if (assigned_elsewhere || read_before || from_input || filtered_before) {
      add3(paste0("sum variable ", v, " is used outside the accumulate pattern"))
      next
    }
    # under conditions: a row where the statement does not run adds 0, which
    # needs conditions on values of the current row only (no LAG/DIF, no
    # variable carried from the previous row)
    if (nested) {
      carried <- union(sum_vars, an$retain_stmt_vars)
      cond_state <- any(vapply(
        entries[[1]]$conds,
        function(e) !is.null(e) && (has_lag_call(e) || any(expr_reads(e) %in% carried)),
        NA
      ))
      if (cond_state) {
        add3("conditional or nested sum statement")
        next
      }
      add2("sum statement under conditions (a row where it does not run adds 0)")
    }
    # the total starts at 0 without a RETAIN value; RETAIN v . starts it
    # missing (it stays missing while the values are missing); a special
    # missing start is not supported here (row by row)
    init <- an$info[[v]]$init
    if (is.null(init)) {
      init <- 0
    }
    if (is.na(init) && !identical(sas_miss_code(init), 1L)) {
      add3("sum statement whose total starts at a special missing value")
      next
    }
    if (isTRUE(init == 0 && 1 / init < 0)) {
      add3("sum statement whose total starts at -0")
      next
    }
    plan <- list(init = init, reset_var = NULL, reset_value = NULL)
    if (!is.null(greset)) {
      if (is.na(init)) {
        add3("sum statement with a missing start and a reset under conditions")
        next
      }
      add2("sum statement with a reset under conditions on the current row")
      plan$reset_stmt <- greset$stmt
      plan$reset_value <- greset$value
    }
    if (length(reset) == 1) {
      rs <- stmts[[reset]]
      if (is.null(an$by) || !sub("first.", "", rs$cond$name, fixed = TRUE) %in% an$by$vars) {
        add3("sum reset not tied to a BY variable")
        next
      }
      plan$reset_var <- rs$cond$name
      plan$reset_value <- const_value(rs$then$value)
      if (is.na(plan$reset_value) && !identical(rs$then$value$code, ".")) {
        add3("sum reset to a special missing value")
        next
      }
      if (isTRUE(plan$reset_value == 0 && 1 / plan$reset_value < 0)) {
        add3("sum statement whose total starts at -0")
        next
      }
      skip_top <- c(skip_top, reset)
    }
    sum_plan[[v]] <- plan
  }

  # LAG/DIF under IF conditions on values of the current row: the queue
  # advances on the rows where the call runs, a lag over those rows
  # (sas_fn_lag(.when =))
  if (length(sc$cond_lags)) {
    carried <- union(sum_vars, an$retain_stmt_vars)
    cond_state <- any(vapply(
      sc$cond_lags,
      function(conds) {
        any(vapply(
          conds,
          function(e) !is.null(e) && (has_lag_call(e) || any(expr_reads(e) %in% carried)),
          NA
        ))
      },
      NA
    ))
    if (cond_state) {
      add3("conditional LAG/DIF (queue updated only when executed)")
    } else {
      add2("LAG/DIF under conditions on the current row")
    }
  }

  # RETAIN on a variable that is assigned in the step carries state across rows.
  # The carry-forward (LOCF / baseline) shape is vectorisable; anything else is L3.
  assigns_var <- function(v) seq_along(stmts) %in% assigned_in(v)
  retained_assigned <- Filter(
    function(v) any(assigns_var(v)),
    setdiff(an$retain_stmt_vars, names(sum_plan))
  )
  state_vars <- union(names(sum_plan), retained_assigned)
  carry_plan <- list()
  recur_plan <- list()
  for (v in retained_assigned) {
    plan <- carry_plan_for(v, which(assigns_var(v)), stmts, an, sc$filters, state_vars)
    if (!is.null(plan)) {
      carry_plan[[v]] <- plan
      add2("retained value carried forward (baseline / LOCF)")
      next
    }
    plan <- recur_plan_for(v, which(assigns_var(v)), stmts, an, sc$filters, state_vars)
    if (is.null(plan)) {
      add3(paste0("RETAIN of assigned variable ", v))
    } else {
      recur_plan[[v]] <- plan
      skip_top <- c(skip_top, plan$reset)
      add2("retained running value (v = v + e)")
    }
  }

  if (snap_outputs) {
    # the column of a sum or carried variable holds its value from the
    # statement that completes it on: every OUTPUT comes after those
    # statements (another top-level statement)
    done_at <- c(
      vapply(sc$sums[sum_vars %in% names(sum_plan)], `[[`, 0L, "idx"),
      vapply(carry_plan, `[[`, 0L, "last"),
      vapply(recur_plan, `[[`, 0L, "idx")
    )
    out_at <- vapply(sc$outputs, `[[`, 0L, "idx")
    if (length(done_at) && min(out_at) <= max(done_at)) {
      add3("explicit OUTPUT")
    } else {
      add2("OUTPUT statements (each writes the output columns where it stands)")
      output_pattern <- list(snap = TRUE)
    }
  }
  if (isTRUE(sc$put_mid)) {
    if (put_mid_ok(list(sum_plan = sum_plan, carry_plan = carry_plan, recur_plan = recur_plan))) {
      add2("PUT before other statements (lines kept by row)")
    } else {
      add3("PUT followed by other executable statements")
    }
  }
  level <- if (length(sc$l3) > 0) {
    "L3"
  } else if (length(sc$l2) > 0) {
    "L2"
  } else {
    "L1"
  }
  reasons <- switch(level, L3 = sc$l3, L2 = sc$l2, L1 = "no cross-row state")
  list(
    level = level,
    reasons = reasons,
    sum_plan = sum_plan,
    skip_top = skip_top,
    output_pattern = output_pattern,
    carry_plan = carry_plan,
    recur_plan = recur_plan
  )
}

# Why a match-merge step has no vectorised form (character(0): it has one).
# The vectorised input table holds the values the data sets write; a variable
# read by MERGE that the step assigns or retains keeps the changed value on
# the next row of its BY group where its data set has no row, which only the
# row-wise path does.  A RETAIN without an initial value of a variable read
# by MERGE that the step never assigns changes only the order of the
# variables (variables read by MERGE are retained anyway): not a reason.
#
# A variable read by MERGE that the step only assigns (no RETAIN initial
# value) differs from the input table only on a row where no data set that
# holds it writes and no new BY group starts (merge_assigned_vars()); the
# vectorised input table checks for such rows at run time
# (sas_rt_merge_input(assigned =)) and the step is re-run row by row when
# there is one.
merge_row_reasons <- function(an) {
  rd <- an$readers[[1]]
  vars <- unique(vctrs::list_unchop(
    lapply(rd$datasets, `[[`, "out_names"),
    ptype = character(),
    name_spec = rlang::zap()
  ))
  init_retained <- Filter(function(v) !is.null(an$info[[v]]$init), an$retain_stmt_vars)
  hit <- intersect(vars, init_retained)
  if (length(hit)) {
    return(paste0(
      "MERGE with an assignment to or RETAIN of a variable read by MERGE (",
      paste(hit, collapse = ", "),
      ")"
    ))
  }
  character()
}

# The variables read by MERGE that the step assigns (see merge_row_reasons()).
merge_assigned_vars <- function(an) {
  rd <- if (length(an$readers)) an$readers[[1]]
  if (!identical(rd$stmt, "merge") || is.null(rd$by_spec)) {
    return(character())
  }
  vars <- unique(vctrs::list_unchop(
    lapply(rd$datasets, `[[`, "out_names"),
    ptype = character(),
    name_spec = rlang::zap()
  ))
  assigned <- unique(stmts_collect(an$stmts, stmt_assigns_all_own))
  intersect(vars, assigned)
}

# Executable statements before the top-level read (SET, MERGE, INPUT). They
# run at the top of every iteration, also on the one where the read meets the
# end of the input and the step stops, and they see the previous row's input
# variables. A leading run of `v = <literal>;` gives the same result when it
# runs right after the read: it reads nothing, the literal has the type of v
# (no conversion, nothing logged on the extra run), and v is a variable the
# step creates that the read neither reads nor writes and that is not
# retained. Returns `list(stmts, why)`: `stmts` the statements with that run
# moved to just after the read (NULL when nothing is to be moved or it cannot
# be), `why` what blocks the move (NULL when nothing does).
before_read_move <- function(an) {
  stmts <- an$stmts
  rdr <- which(vapply(
    stmts,
    function(s) s$stmt %in% c("set", "merge", "update", "input"),
    logical(1)
  ))
  if (length(rdr) == 0) {
    return(list(stmts = NULL, why = NULL))
  }
  r <- rdr[1]
  pre <- which(!vapply(stmts[seq_len(r - 1L)], is_decl, logical(1)))
  if (length(pre) == 0) {
    return(list(stmts = NULL, why = NULL))
  }
  used_by_read <- unique(c(
    unlist(stmts[[r]], use.names = FALSE),
    unlist(an$infile, use.names = FALSE)
  ))
  for (i in pre) {
    s <- stmts[[i]]
    if (s$stmt != "assign") {
      what <- switch(
        s$stmt,
        sum = "sum statement",
        subset_if = "subsetting IF",
        paste0(toupper(s$stmt), " statement")
      )
      return(list(stmts = NULL, why = what))
    }
    if (s$target$node != "var") {
      return(list(stmts = NULL, why = "assignment to an array element"))
    }
    v <- s$target$name
    inf <- an$info[[v]]
    if (is.null(inf) || v %in% c("_n_", "_error_") || inf$kind != "data") {
      return(list(stmts = NULL, why = "assignment to an automatic variable"))
    }
    if (isTRUE(inf$retained) || v %in% an$retain_stmt_vars) {
      return(list(stmts = NULL, why = paste0("assignment to retained variable ", v)))
    }
    if (v %in% used_by_read) {
      return(list(stmts = NULL, why = paste0("assignment to variable ", v, " used by the read")))
    }
    lit <- switch(s$value$node, num = "num", missing = "num", str = "char", NA_character_)
    if (is.na(lit)) {
      return(list(stmts = NULL, why = "assignment of an expression that is not a literal"))
    }
    if (!identical(lit, inf$type)) {
      return(list(stmts = NULL, why = paste0("type conversion in the assignment to ", v)))
    }
  }
  rest <- setdiff(seq_along(stmts), pre)
  at <- match(r, rest)
  list(stmts = stmts[c(rest[seq_len(at)], pre, rest[-seq_len(at)])], why = NULL)
}

# A top-level `if c then do; v1 = e1; ...; vk = ek; end;` (no ELSE, the block
# only assignments to variables) as k statements `if c then vi = ei;`:
#   if first.id then do; base = .; locf = .; end;
#   -> if first.id then base = .; if first.id then locf = .;
# Row by row both run the same assignments in the same order on the same rows
# when evaluating c again gives the same value and has no effect of its own:
# c reads none of v1..vk (cond_pure()). The assignments keep their nodes
# (lines and columns of their NOTEs). Returns the statements, or NULL when no
# statement is split.
split_if_do <- function(an) {
  stmts <- an$stmts
  hit <- FALSE
  out <- vector("list", length(stmts))
  for (i in seq_along(stmts)) {
    s <- stmts[[i]]
    out[[i]] <- list(s)
    if (
      s$stmt != "if" ||
        !is.null(s[["else"]]) ||
        s$then$stmt != "do" ||
        !identical(s$then$kind, "block") ||
        length(s$then$body) == 0L
    ) {
      next
    }
    body <- s$then$body
    if (
      !all(vapply(
        body,
        function(b) identical(b$stmt, "assign") && identical(b$target$node, "var"),
        NA
      ))
    ) {
      next
    }
    targets <- vapply(body, function(b) b$target$name, "")
    if (any(expr_reads(s$cond) %in% targets) || !cond_pure(s$cond, an)) {
      next
    }
    hit <- TRUE
    out[[i]] <- lapply(body, function(b) {
      x <- s
      x$then <- b
      x
    })
  }
  if (!hit) {
    return(NULL)
  }
  vctrs::list_unchop(out, ptype = list(), name_spec = rlang::zap())
}

# RETURN as the ELSE branch of the rest of the step: the statements of the
# step with each top-level `if c then return;` written `if not c then do;
# <rest>; end;`, each `if c then do; <b>; return; end;` written `if c then
# do; <b>; end; else do; <rest>; end;` and a top-level `return;` ending the
# step (the declarations after it stay, the rest never runs).  The row that
# returns runs nothing more and reaches the end of the iteration, where the
# implicit output writes it, as RETURN does.  NULL when the step has no such
# RETURN or another one (in a loop, in an ELSE, with LINK or GOTO).
return_as_else <- function(an) {
  stmts <- an$stmts
  is_ret <- function(x) identical(x$stmt, "return")
  if (!stmt_any(stmts, is_ret) || stmt_any(stmts, function(x) x$stmt %in% c("link", "goto"))) {
    return(NULL)
  }
  ret_rest_else(stmts, an)
}

ret_rest_else <- function(stmts, an) {
  is_ret <- function(x) identical(x$stmt, "return")
  for (k in seq_along(stmts)) {
    s <- stmts[[k]]
    if (!stmt_any(list(s), is_ret)) {
      next
    }
    head <- stmts[seq_len(k - 1L)]
    rest <- stmts[-seq_len(k)]
    decl <- Filter(is_decl, rest)
    exec <- Filter(Negate(is_decl), rest)
    if (is_ret(s)) {
      return(c(head, decl))
    }
    if (!identical(s$stmt, "if") || !is.null(s[["else"]])) {
      return(NULL)
    }
    th <- s$then
    if (is_ret(th)) {
      b <- list()
    } else if (identical(th$stmt, "do") && identical(th$kind, "block") && length(th$body)) {
      n <- length(th$body)
      if (!is_ret(th$body[[n]]) || stmt_any(th$body[-n], is_ret)) {
        return(NULL)
      }
      b <- th$body[-n]
    } else {
      return(NULL)
    }
    exec <- if (length(exec)) ret_rest_else(exec, an) else list()
    if (is.null(exec)) {
      return(NULL)
    }
    block <- function(body, at) {
      structure(
        list(stmt = "do", kind = "block", body = body, line = at$line, span = at$span),
        class = c("sas_stmt_do", "sas_stmt")
      )
    }
    if (!length(b) && !length(exec)) {
      # `if c then return;` at the end: only its condition, which must have
      # no effect
      if (!cond_pure(s$cond, an)) {
        return(NULL)
      }
      return(c(head, decl))
    }
    x <- s
    if (!length(b)) {
      x$cond <- structure(
        list(node = "unary", op = "not", arg = s$cond, line = s$cond$line, span = s$cond$span),
        class = c("sas_unary", "sas_node")
      )
      x$then <- block(exec, s)
    } else {
      x$then <- block(b, th)
      if (length(exec)) {
        x[["else"]] <- block(exec, s)
      }
    }
    return(c(head, list(x), decl))
  }
  stmts
}

# Is evaluating condition `e` free of effects (no NOTE, no _ERROR_, no LAG/DIF
# queue, no conversion)?  FIRST./LAST. and numeric variables, numeric or
# character constants, comparisons of such operands of one type, MISSING() of
# a variable, NOT, AND and OR of such conditions.
cond_pure <- function(e, an) {
  ty <- function(x) {
    switch(
      x$node,
      num = ,
      missing = "num",
      str = "char",
      var = {
        if (startsWith(x$name, "first.") || startsWith(x$name, "last.")) {
          "num"
        } else if (startsWith(x$name, "_") && endsWith(x$name, "_")) {
          # automatic variables (_ERROR_, _N_, _IORC_ ...) change during the
          # step: a condition reading them is not repeatable
          NA_character_
        } else {
          t <- an$info[[x$name]]$type
          if (is.character(t) && length(t) == 1L && t %in% c("num", "char")) t else NA_character_
        }
      },
      NA_character_
    )
  }
  switch(
    e$node,
    var = identical(ty(e), "num"),
    unary = identical(e$op, "not") && cond_pure(e$arg, an),
    binary = e$op %in% c("and", "or") && cond_pure(e$lhs, an) && cond_pure(e$rhs, an),
    compare = !isTRUE(e$colon) &&
      e$op %in% cmp_ops &&
      !is.na(ty(e$lhs)) &&
      identical(ty(e$lhs), ty(e$rhs)),
    is_missing = !is.na(ty(e$lhs)),
    call = identical(e$name, "missing") &&
      is.null(e$lag) &&
      length(e$args) == 1L &&
      identical(e$args[[1]]$node, "var") &&
      !is.na(ty(e$args[[1]])),
    FALSE
  )
}

has_lag_call <- function(e) {
  found <- FALSE
  walk_expr(e, function(x) if (x$node == "call" && !is.null(x$lag)) found <<- TRUE)
  found
}

# Does statement `s`, or a statement of its blocks, call LAG or DIF?
stmt_has_lag <- function(s) {
  # an explicit stack (deeply nested blocks)
  todo <- list(s)
  while (length(todo)) {
    x <- todo[[length(todo)]]
    todo[[length(todo)]] <- NULL
    if (any(vapply(stmt_exprs(x), function(e) !is.null(e) && has_lag_call(e), NA))) {
      return(TRUE)
    }
    todo <- c(todo, stmt_children(x))
  }
  FALSE
}

# `v = e;` or `if c then v = e;` (top level, no ELSE) -> list(cond, value)
carry_assign <- function(s, v) {
  if (s$stmt == "assign" && s$target$node == "var" && s$target$name == v) {
    return(list(cond = NULL, value = s$value))
  }
  if (
    s$stmt == "if" &&
      is.null(s[["else"]]) &&
      s$then$stmt == "assign" &&
      s$then$target$node == "var" &&
      s$then$target$name == v
  ) {
    return(list(cond = s$cond, value = s$then$value))
  }
  NULL
}

# A retained variable whose value is carried forward from the last row on
# which one of its assignments fired:
#   retain base; if first.id then base = aval;
#   retain base; if first.id then base = .; if ablfl = 'Y' then base = aval;
# Row-by-row this is base[r] = value of the last assignment that fired on row r,
# otherwise base[r - 1]; it equals a vectorised forward fill when
#   * every assignment is a top-level `v = e;` / `if c then v = e;`,
#   * c and e depend on the current row only (no LAG/DIF, no retained or sum
#     variables, not v itself),
#   * v is not read before its first assignment or between its assignments,
#   * no subsetting IF / DELETE sits between the first and last assignment,
#   * v does not come from the input data set (SET would overwrite it).
# Returns NULL when the shape is not provably equivalent.
carry_plan_for <- function(v, idx, stmts, an, filters, state_vars) {
  input_vars <- vctrs::list_unchop(
    lapply(an$readers, function(r) {
      if (r$stmt == "input") {
        input_var_names(r)
      } else {
        vctrs::list_unchop(
          lapply(r$datasets, `[[`, "out_names"),
          ptype = character(),
          name_spec = rlang::zap()
        )
      }
    }),
    ptype = character(),
    name_spec = rlang::zap()
  )
  if (v %in% input_vars) {
    return(NULL)
  }
  sets <- list()
  for (k in idx) {
    a <- carry_assign(stmts[[k]], v)
    if (is.null(a)) {
      return(NULL)
    }
    for (e in Filter(Negate(is.null), list(a$value, a$cond))) {
      if (has_lag_call(e) || any(expr_reads(e) %in% state_vars)) return(NULL)
    }
    sets <- c(sets, list(list(idx = k, cond = a$cond, value = a$value)))
  }
  first <- min(idx)
  last <- max(idx)
  reads_v <- function(ks) any(vapply(stmts[ks], function(s) v %in% stmt_reads(s), logical(1)))
  if (first > 1 && reads_v(seq_len(first - 1L))) {
    return(NULL)
  }
  mid <- setdiff(seq.int(first, last), idx)
  if (length(mid) > 0 && reads_v(mid)) {
    return(NULL)
  }
  if (any(filters > first & filters < last)) {
    return(NULL)
  }
  list(sets = sets, last = last)
}

# A retained running value (a recurrence on the value of the previous row):
#   retain t 0; t = t + x;
#   retain n; if first.id then n = 0; n = n + 1;
# Row by row, t[r] = t[r - 1] + e[r] (the + operator: missing when either
# operand is missing, and from then on until a reset), starting from the
# RETAIN value, or from the reset value on the rows of the FIRST. flag. It is
# computed over the column (sas_rt_recur_add()) when
#   * t is numeric, not from the input data set, assigned only by one
#     top-level `t = t + e;` (or `t = e + t;`) and at most one top-level
#     `if first.b then t = c;` before it (b a BY variable, c a number or `.`);
#   * e is numeric and depends on the current row only (it does not read t,
#     a retained or sum variable, the LAG/DIF calls run on every row);
#   * t is not read before that statement, no subsetting IF or DELETE comes
#     before it, the RETAIN value is a number or `.`.
# Returns NULL when the shape is not provably equivalent.
recur_plan_for <- function(v, idx, stmts, an, filters, state_vars) {
  inf <- an$info[[v]]
  if (!identical(inf$type, "num") || v %in% reader_out_vars(an)) {
    return(NULL)
  }
  is_rec <- function(s) {
    s$stmt == "assign" &&
      identical(s$target$node, "var") &&
      identical(s$target$name, v) &&
      identical(s$value$node, "binary") &&
      identical(s$value$op, "+") &&
      # (a value whose arithmetic can stop runs as one unit, mv_zone.R)
      !identical(s$value$mvz, "m") &&
      xor(
        identical(s$value$lhs$node, "var") && identical(s$value$lhs$name, v),
        identical(s$value$rhs$node, "var") && identical(s$value$rhs$name, v)
      )
  }
  rec <- idx[vapply(stmts[idx], is_rec, NA)]
  if (length(rec) != 1L) {
    return(NULL)
  }
  k <- rec
  s <- stmts[[k]]
  side <- if (identical(s$value$lhs$node, "var") && identical(s$value$lhs$name, v)) "lhs" else "rhs"
  e <- if (side == "lhs") s$value$rhs else s$value$lhs
  if (
    v %in%
      expr_reads(e) ||
      any(expr_reads(e) %in% state_vars) ||
      !identical(tryCatch(expr_type(e, an)$type, error = function(err) NA), "num")
  ) {
    return(NULL)
  }
  reset <- setdiff(idx, k)
  if (length(reset) > 1L) {
    return(NULL)
  }
  plan <- list(idx = k, side = side, reset = reset, reset_var = NULL, reset_value = NULL)
  if (length(reset) == 1L) {
    rs <- stmts[[reset]]
    if (reset > k || !is_reset(rs, v) || is.null(an$by)) {
      return(NULL)
    }
    if (!sub("first.", "", rs$cond$name, fixed = TRUE) %in% an$by$vars) {
      return(NULL)
    }
    rv <- const_value(rs$then$value)
    if (is.na(rv) && !identical(rs$then$value$code, ".")) {
      return(NULL)
    }
    plan$reset_var <- rs$cond$name
    plan$reset_value <- rv
  }
  init <- inf$init
  if (is.null(init)) {
    init <- NA_real_
  }
  if (!is.numeric(init) || (is.na(init) && !identical(sas_miss_code(init), 1L))) {
    return(NULL)
  }
  plan$init <- as.numeric(init)
  before <- setdiff(seq_len(k - 1L), reset)
  if (any(vapply(stmts[before], function(x) v %in% stmt_reads(x), NA))) {
    return(NULL)
  }
  if (any(filters < k)) {
    return(NULL)
  }
  plan
}

# The variables the SET, MERGE, UPDATE and INPUT statements of a step write.
reader_out_vars <- function(an) {
  vctrs::list_unchop(
    lapply(an$readers, function(r) {
      if (r$stmt == "input") {
        input_var_names(r)
      } else {
        vctrs::list_unchop(
          lapply(r$datasets, `[[`, "out_names"),
          ptype = character(),
          name_spec = rlang::zap()
        )
      }
    }),
    ptype = character(),
    name_spec = rlang::zap()
  )
}

# The value of a numeric constant operand: a literal, a signed literal or an
# arithmetic operation on such operands (the operation itself valid); NULL
# for anything else.
const_num_value <- function(e) ast_fold(e, const_num_step)

const_num_step <- function(e) {
  switch(
    e$node,
    num = if (identical(e$kind, "num")) e$value,
    unary = if (e$op %in% c("-", "+")) {
      ast_open(list(e$arg), function(v) {
        v <- v[[1L]]
        if (!is.null(v)) (if (e$op == "-") -v else v)
      })
    },
    binary = if (e$op %in% c("+", "-", "*", "/", "**")) {
      ast_open(list(e$lhs, e$rhs), function(v) {
        a <- v[[1L]]
        b <- v[[2L]]
        if (is.null(a) || is.null(b)) {
          return(NULL)
        }
        if (e$op == "/" && b == 0) {
          return(NULL)
        }
        if (e$op == "**" && ((a == 0 && b <= 0) || (a < 0 && b != trunc(b)))) {
          return(NULL)
        }
        v <- switch(e$op, "+" = a + b, "-" = a - b, "*" = a * b, "/" = a / b, "**" = a^b)
        if (is.finite(v)) v
      })
    },
    NULL
  )
}

# Does a statement of `stmts`, or of their blocks, have kind `kind`?
has_stmt <- function(stmts, kind) stmt_any(stmts, function(s) s$stmt %in% kind)

# A PUT before other statements of a vectorised step writes the values its
# columns hold where it stands (sas_rt_put_keep()). A sum statement or a
# carried (retained) variable gets its column from the statement that
# completes it, so its value earlier in the row is not there: such steps keep
# the row loop.
put_mid_ok <- function(an) {
  !length(an$sum_plan) && !length(an$carry_plan) && !length(an$recur_plan)
}
