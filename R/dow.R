# The DOW loop as a flat step (spec 12 section 16: classifier lowering).
#
#   data want;
#     do until (last.g);
#       set have; by g;
#       total = sum(total, val);
#       n + 1;
#       <unconditional assignments, OUTPUT>
#     end;
#     <after>
#   run;
#
# runs one iteration of the step per BY group of g: the variables the loop
# assigns start missing on the first row of the group and keep their values
# from row to row within it, and <after> runs on the last row. The same rows
# and values come from the flat step
#
#   set have; by g;
#   if first.g then total = .;     (each `v = sum(v, e)`, as `v + e`)
#   total + val;
#   n + 1;
#   <the same assignments and OUTPUT statements>
#   if last.g then do; <after>; end;
#   if last.g then output;         (only without an OUTPUT statement)
#
# when the loop assigns every other variable unconditionally before it reads
# it (so the value carried within the group is never seen), `v = sum(v, e)`
# is the only statement of the loop that reads or assigns v, and nothing
# before the loop is executable. Assignments at the end of <after> that follow
# the last OUTPUT statement to a variable of a `v = sum(v, e)` are dropped:
# the next iteration starts it missing, and the flat step assigns it anyway
# (an assignment to another variable stays: dropping it would make the
# variable uninitialized in the log). dow_flatten() returns the analysis
# with the flat statements (the converted variables retained), or NULL when the
# step is not of this shape; sas_analyze() keeps it only when the flat step is
# vectorised (L2).

dow_flatten <- function(an) {
  stmts <- an$stmts
  if (is.null(an$by) || any(c("_n_", "_error_") %in% an$uses)) {
    return(NULL)
  }
  exec <- which(!vapply(stmts, is_decl, NA))
  if (!length(exec)) {
    return(NULL)
  }
  lp <- stmts[[exec[1]]]
  if (
    !identical(lp$stmt, "do") ||
      !identical(lp$kind, "until") ||
      !identical(lp$cond$node, "var") ||
      !startsWith(lp$cond$name, "last.")
  ) {
    return(NULL)
  }
  x <- sub("^last[.]", "", lp$cond$name)
  if (!x %in% an$by$vars) {
    return(NULL)
  }
  body <- lp$body
  bexec <- which(!vapply(body, is_decl, NA))
  if (!length(bexec) || !identical(body[[bexec[1]]]$stmt, "set")) {
    return(NULL)
  }
  retained <- function(v) isTRUE(an$info[[v]]$retained) || v %in% an$retain_stmt_vars
  # `v = sum(v, e)` -> the sum statement `v + e`
  as_sum <- function(s) {
    if (
      !identical(s$stmt, "assign") ||
        !identical(s$target$node, "var") ||
        !identical(s$value$node, "call") ||
        !identical(s$value$name, "sum") ||
        length(s$value$args) != 2L
    ) {
      return(NULL)
    }
    v <- s$target$name
    a <- s$value$args
    self <- vapply(a, function(e) identical(e$node, "var") && identical(e$name, v), NA)
    if (sum(self) != 1L || v %in% expr_reads(a[[which(!self)]]) || retained(v)) {
      return(NULL)
    }
    # the place of the SUM call: its missing results are counted in the log
    # as before (a missing total and a missing value give a missing result)
    mv_at <- if (!is.null(s$value$col)) c(s$value$line, s$value$col)
    structure(
      list(
        stmt = "sum",
        target = s$target,
        value = a[[which(!self)]],
        line = s$line,
        mv_at = mv_at
      ),
      class = c("sas_stmt_sum", "sas_stmt")
    )
  }
  flat <- list()
  conv <- character()
  assigned <- character()
  body_assigns <- unique(unlist(lapply(body, stmt_assigns)))
  for (i in seq_along(body)) {
    s <- body[[i]]
    sm <- as_sum(s)
    if (!is.null(sm)) {
      conv <- c(conv, sm$target$name)
      flat <- c(flat, list(sm))
      next
    }
    if (is_decl(s) || s$stmt %in% c("set", "output", "sum")) {
      flat <- c(flat, list(s))
      next
    }
    ok <- switch(
      s$stmt,
      assign = identical(s$target$node, "var") && !retained(s$target$name),
      "if" = is.null(s[["else"]]) && s$then$stmt %in% c("sum", "output"),
      FALSE
    )
    if (!ok) {
      return(NULL)
    }
    # a variable of the loop read before the loop assigns it on this row (a
    # sum statement's variable is retained: its value is the carried one in
    # both forms)
    early <- setdiff(intersect(stmt_reads(s), body_assigns), c(assigned, conv, sum_targets(body)))
    if (length(early)) {
      return(NULL)
    }
    assigned <- c(assigned, stmt_assigns(s))
    flat <- c(flat, list(s))
  }
  if (any(duplicated(conv)) || any(conv %in% assigned)) {
    return(NULL)
  }
  # the reset of each converted variable, right after the BY statement (or the SET)
  first <- paste0("first.", x)
  resets <- lapply(conv, function(v) {
    structure(
      list(
        stmt = "if",
        cond = structure(
          list(node = "var", name = first, text = first, line = lp$line),
          class = c("sas_var", "sas_node")
        ),
        then = structure(
          list(
            stmt = "assign",
            target = structure(
              list(node = "var", name = v, text = v, line = lp$line),
              class = c("sas_var", "sas_node")
            ),
            value = structure(
              list(node = "missing", code = ".", text = ".", line = lp$line),
              class = c("sas_missing", "sas_node")
            ),
            line = lp$line
          ),
          class = c("sas_stmt_assign", "sas_stmt")
        ),
        line = lp$line
      ),
      class = c("sas_stmt_if", "sas_stmt")
    )
  })
  kinds <- vapply(flat, `[[`, "", "stmt")
  at <- max(which(kinds %in% c("set", "by")))
  flat <- c(flat[seq_len(at)], resets, flat[seq_along(flat) > at])
  # the statements after the loop
  after <- stmts[seq_along(stmts) > exec[1]]
  has_out <- has_stmt(c(body, after), "output")
  if (has_out) {
    outs <- which(vapply(after, function(s) has_stmt(list(s), "output"), NA))
    last_out <- if (length(outs)) max(outs) else 0L
    k <- length(after)
    while (k > last_out) {
      s <- after[[k]]
      later <- after[seq_along(after) > k]
      dead <- identical(s$stmt, "assign") &&
        identical(s$target$node, "var") &&
        s$target$name %in% conv &&
        !retained(s$target$name) &&
        !s$target$name %in% unlist(lapply(later, stmt_reads))
      if (dead) {
        after <- after[-k]
      } else if (!is_decl(s) && !identical(s$stmt, "assign")) {
        # (an assignment that stays does not stop the search: a dropped
        # assignment before it is dead when nothing after it reads the
        # variable)
        break
      }
      k <- k - 1L
    }
  }
  lastv <- structure(
    list(node = "var", name = lp$cond$name, text = lp$cond$name, line = lp$line),
    class = c("sas_var", "sas_node")
  )
  after_exec <- Filter(Negate(is_decl), after)
  tail <- list()
  if (length(after_exec) == 1L && identical(after_exec[[1]]$stmt, "output")) {
    tail <- list(structure(
      list(stmt = "if", cond = lastv, then = after_exec[[1]], line = lp$line),
      class = c("sas_stmt_if", "sas_stmt")
    ))
  } else {
    if (length(after_exec)) {
      tail <- list(structure(
        list(
          stmt = "if",
          cond = lastv,
          then = structure(
            list(stmt = "do", kind = "block", body = after_exec, line = lp$line),
            class = c("sas_stmt_do", "sas_stmt")
          ),
          line = lp$line
        ),
        class = c("sas_stmt_if", "sas_stmt")
      ))
    }
    if (!has_out) {
      tail <- c(
        tail,
        list(structure(
          list(
            stmt = "if",
            cond = lastv,
            then = structure(
              list(stmt = "output", targets = character(), line = lp$line),
              class = c("sas_stmt_output", "sas_stmt")
            ),
            line = lp$line
          ),
          class = c("sas_stmt_if", "sas_stmt")
        ))
      )
    }
  }
  an$stmts <- c(
    stmts[seq_len(exec[1] - 1L)],
    flat,
    Filter(is_decl, after),
    tail
  )
  for (v in conv) {
    an$info[[v]]$retained <- TRUE
  }
  an$dow <- TRUE
  an
}

# The variables of the sum statements in `stmts` and their blocks.
sum_targets <- function(stmts) {
  unlist(lapply(stmts, function(z) {
    c(if (identical(z$stmt, "sum")) z$target$name, sum_targets(stmt_children(z)))
  }))
}
