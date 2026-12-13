# A read-only hash look-up as a keyed match (vectorised DATA steps).
#
# The look-up idiom
#
#   if 0 then set L;
#   if _n_ = 1 then do;
#     declare hash h(dataset: 'L');
#     h.definekey('k'); h.definedata('d1', 'd2'); h.definedone();
#   end;
#   set driver;
#   if h.find() ne 0 then call missing(d1, d2);
#
# reads a table once and then looks each row up in it. hash_lookup_form()
# rewrites such a step for the vectorised generator: the `if 0 then set`
# reader and the DECLARE block go (their variables and attributes stay), and
# each look-up becomes one `hlookup` statement. sas_analyze() keeps the
# rewrite only when the step then becomes L1 or L2; the row-by-row form (and
# the re-run after a data error) translates the original statements.
#
# The forms of the look-up (no argument to FIND or CHECK):
#   A  `if h.find() [ne 0] then call missing(<data variables>);`, also
#      `rc = h.find(); if rc [ne 0] then call missing(<data variables>);`:
#      the table values where the key is found, missing elsewhere;
#   B  `rc = h.find();` with data variables that are not retained: the table
#      values where found, the values the variables have there elsewhere;
#   C  `rc = h.check();`: only the return code.
# A miss after a hit with retained data variables (`if 0 then set`) keeps the
# values of the last hit row: that form keeps the row-by-row path.
#
# At run time (sas_rt_hash_table(), sas_rt_hash_lookup() in hash.R) the
# table's keys become one code vector and each look-up is one match(): the
# first observation of a key wins, which is what DATASET: loads without
# MULTIDATA: and what FIND returns first with it.

# The step `an` with its read-only hash look-ups rewritten, NULL when the step
# does not have that shape.
hash_lookup_form <- function(an) {
  objs <- an$objects
  if (!length(objs) || !all(vapply(objs, identical, NA, "hash"))) {
    return(NULL)
  }
  stmts <- an$stmts
  n <- length(stmts)
  info <- an$info
  known <- function(v) {
    inf <- info[[v]]
    !is.null(inf) && !is.na(inf$type)
  }
  is_num <- function(e, v) {
    identical(e$node, "num") && isTRUE(as.numeric(e$value) == v)
  }
  is_method <- function(e, obj = NULL, method = c("find", "check")) {
    identical(e$node, "method") &&
      e$method %in% method &&
      !length(e$args) &&
      (is.null(obj) || identical(e$obj, obj))
  }
  # `x` or `x ne 0`, x the method call (or the return code variable `rc`)
  ne0_of <- function(e) {
    if (identical(e$node, "compare") && identical(e$op, "^=") && is_num(e$rhs, 0)) e$lhs else e
  }
  # the DECLARE block: `if _n_ = 1 then do; <declare, definekey, definedata,
  # definedone> end;`
  decl_block <- function(s) {
    c <- s$cond
    identical(s$stmt, "if") &&
      is.null(s[["else"]]) &&
      identical(c$node, "compare") &&
      identical(c$op, "=") &&
      identical(c$lhs$node, "var") &&
      identical(c$lhs$name, "_n_") &&
      is_num(c$rhs, 1) &&
      identical(s$then$stmt, "do") &&
      identical(s$then$kind, "block") &&
      length(s$then$body) > 0L &&
      all(vapply(s$then$body, function(b) b$stmt %in% c("declare", "method"), NA))
  }
  # `if 0 then set L;` (KEEP=, DROP=, RENAME= only)
  zero_set <- function(s) {
    r <- s$then
    identical(s$stmt, "if") &&
      is.null(s[["else"]]) &&
      is_num(s$cond, 0) &&
      identical(r$stmt, "set") &&
      length(r$datasets) == 1L &&
      is.null(r$end) &&
      is.null(r$nobs) &&
      is.null(r$point) &&
      is.null(r$by_spec) &&
      all(names(r$datasets[[1]]$options) %in% c("keep", "drop", "rename"))
  }
  tables <- list()
  dropped <- integer()
  ghost <- character()
  decl_at <- NA_integer_
  first_read <- NA_integer_
  started <- FALSE
  for (i in seq_len(n)) {
    s <- stmts[[i]]
    if (s$stmt %in% c("set", "merge", "update", "input")) {
      if (is.na(first_read)) {
        first_read <- i
      }
      next
    }
    if (is_decl(s)) {
      next
    }
    if (!started && zero_set(s)) {
      dropped <- c(dropped, i)
      ghost <- c(ghost, s$then$datasets[[1]]$out_names)
      next
    }
    if (!started && is.na(decl_at) && decl_block(s)) {
      decl_at <- i
      dropped <- c(dropped, i)
      next
    }
    started <- TRUE
  }
  if (is.na(decl_at) || is.na(first_read)) {
    return(NULL)
  }
  # the objects of the DECLARE block
  for (b in stmts[[decl_at]]$then$body) {
    if (b$stmt == "declare") {
      if (b$class != "hash" || !is.null(b$ds_read)) {
        return(NULL)
      }
      tags <- vapply(b$args, function(a) a$tag %||% "", "")
      if (!all(tags %in% c("dataset", "multidata")) || anyDuplicated(tags)) {
        return(NULL)
      }
      ds <- Find(function(a) identical(a$tag, "dataset"), b$args)
      md <- Find(function(a) identical(a$tag, "multidata"), b$args)
      if (is.null(ds) || !identical(ds$value$node, "str")) {
        return(NULL)
      }
      nm <- tolower(trimws(ds$value$value))
      if (!grepl("^[a-z_][a-z0-9_]*$", nm) || is.null(an$meta[[nm]])) {
        return(NULL)
      }
      multi <- FALSE
      if (!is.null(md)) {
        if (!identical(md$value$node, "str")) {
          return(NULL)
        }
        m <- tolower(trimws(md$value$value))
        if (!m %in% c("y", "yes", "n", "no")) {
          return(NULL)
        }
        multi <- m %in% c("y", "yes")
      }
      if (!is.null(tables[[b$name]])) {
        return(NULL)
      }
      tables[[b$name]] <- list(
        obj = b$name,
        dataset = nm,
        multi = multi,
        line = as.integer(b$line),
        done = FALSE
      )
    } else {
      e <- b$call
      t <- tables[[e$obj]]
      if (is.null(t) || isTRUE(t$done)) {
        return(NULL)
      }
      if (e$method == "definedone") {
        if (length(e$args)) {
          return(NULL)
        }
        tables[[e$obj]]$done <- TRUE
      } else if (e$method %in% c("definekey", "definedata")) {
        ok <- length(e$args) > 0L &&
          all(vapply(
            e$args,
            function(a) is.null(a$tag) && identical(a$value$node, "str"),
            NA
          ))
        if (!ok) {
          return(NULL)
        }
      } else {
        return(NULL)
      }
    }
  }
  if (!length(tables) || !setequal(names(tables), names(objs))) {
    return(NULL)
  }
  for (o in names(tables)) {
    def <- an$obj_def[[o]]
    keys <- def$keys
    data <- if (length(def$data)) def$data else keys
    if (
      !isTRUE(tables[[o]]$done) ||
        !length(keys) ||
        anyNA(keys) ||
        anyNA(data) ||
        anyDuplicated(keys) ||
        anyDuplicated(data) ||
        !all(vapply(c(keys, data), known, NA))
    ) {
      return(NULL)
    }
    # FIND sets the key variables to their own values when they are the data
    if (length(def$data) && length(intersect(keys, data))) {
      return(NULL)
    }
    tables[[o]]$keys <- keys
    tables[[o]]$data <- if (length(def$data)) data else character()
    tables[[o]]$done <- NULL
    tables[[o]]$always <- decl_at < first_read
  }
  # the look-ups
  retain_vars <- an$retain_stmt_vars %||% character()
  not_retained <- function(v) {
    inf <- info[[v]]
    !isTRUE(inf$retained) && is.null(inf$init) && !v %in% retain_vars
  }
  missing_of <- function(s, data) {
    s <- s %||% list()
    tg <- s$targets
    identical(s$stmt, "call") &&
      identical(s$routine, "missing") &&
      !length(s$args) &&
      length(tg) == length(data) &&
      all(vapply(tg, function(a) identical(a$node, "var"), NA)) &&
      setequal(vapply(tg, `[[`, "", "name"), data) &&
      !anyDuplicated(vapply(tg, `[[`, "", "name"))
  }
  new_stmts <- list()
  used <- character()
  first_lookup <- NA_integer_
  i <- 1L
  while (i <= n) {
    s <- stmts[[i]]
    if (i %in% dropped) {
      i <- i + 1L
      next
    }
    hl <- NULL
    take <- 1L
    if (
      identical(s$stmt, "if") &&
        is.null(s[["else"]]) &&
        is_method(ne0_of(s$cond), method = "find")
    ) {
      e <- ne0_of(s$cond)
      t <- tables[[e$obj]]
      if (!is.null(t) && length(t$data) && missing_of(s$then, t$data)) {
        hl <- list(e = e, rc = NULL, missing = TRUE)
      }
    } else if (
      identical(s$stmt, "assign") &&
        identical(s$target$node, "var") &&
        is_method(s$value)
    ) {
      e <- s$value
      t <- tables[[e$obj]]
      rc <- s$target$name
      if (!is.null(t) && !rc %in% c(t$keys, t$data)) {
        nx <- if (i < n) stmts[[i + 1L]]
        c2 <- if (!is.null(nx) && identical(nx$stmt, "if")) ne0_of(nx$cond)
        if (e$method == "check") {
          hl <- list(e = e, rc = rc, missing = FALSE)
        } else if (
          length(t$data) &&
            identical(c2$node, "var") &&
            identical(c2$name, rc) &&
            is.null(nx[["else"]]) &&
            missing_of(nx$then, t$data)
        ) {
          hl <- list(e = e, rc = rc, missing = TRUE)
          take <- 2L
        } else if (all(vapply(t$data, not_retained, NA))) {
          hl <- list(e = e, rc = rc, missing = FALSE)
        }
      }
    }
    if (is.null(hl)) {
      new_stmts[[length(new_stmts) + 1L]] <- s
      i <- i + 1L
      next
    }
    e <- hl$e
    t <- tables[[e$obj]]
    if (is.na(first_lookup)) {
      first_lookup <- length(new_stmts) + 1L
    }
    used <- c(used, e$obj)
    new_stmts[[length(new_stmts) + 1L]] <- list(
      stmt = "hlookup",
      obj = e$obj,
      method = e$method,
      rc = hl$rc,
      missing = hl$missing,
      keys = t$keys,
      data = if (e$method == "find") t$data else character(),
      line = s$line,
      col = s$col
    )
    i <- i + take
  }
  if (is.na(first_lookup)) {
    return(NULL)
  }
  # no other use of the objects; nothing reads the data variables, or
  # writes the row, before the first look-up
  has_obj <- function(x) {
    hit <- FALSE
    for (ex in Filter(Negate(is.null), stmt_exprs(x))) {
      walk_expr(ex, function(y) {
        if (identical(y$node, "method") || identical(y$node, "obj_attr")) hit <<- TRUE
      })
    }
    hit || x$stmt %in% c("declare", "method")
  }
  data_all <- unique(unlist(lapply(tables, `[[`, "data"), use.names = FALSE))
  # the variables a look-up sets are neither sum statement targets nor
  # array elements (their values would come from the plans of those)
  set_vars <- c(data_all, unlist(lapply(new_stmts, function(x) x$rc), use.names = FALSE))
  sum_targets <- unlist(
    lapply(new_stmts, function(x) {
      stmt_collect(x, function(y) if (identical(y$stmt, "sum")) y$target$name)
    }),
    use.names = FALSE
  )
  arr_elems <- unlist(lapply(an$arrays, `[[`, "elems"), use.names = FALSE)
  if (length(intersect(set_vars, c(sum_targets, arr_elems)))) {
    return(NULL)
  }
  for (k in seq_along(new_stmts)) {
    s <- new_stmts[[k]]
    if (identical(s$stmt, "hlookup")) {
      next
    }
    if (stmt_any(list(s), has_obj)) {
      return(NULL)
    }
    if (k < first_lookup) {
      # (the target of an assignment is written, not read)
      reads <- if (identical(s$stmt, "assign") && identical(s$target$node, "var")) {
        expr_reads(s$value)
      } else {
        stmt_reads(s)
      }
      if (length(intersect(reads, data_all))) {
        return(NULL)
      }
      if (stmt_any(list(s), function(x) x$stmt %in% c("output", "put"))) return(NULL)
    }
  }
  if (!setequal(unique(used), names(tables))) {
    return(NULL)
  }
  out <- an
  out$stmts <- new_stmts
  zero <- stmts[setdiff(dropped, decl_at)]
  zero_k <- vapply(zero, function(z) z$then$ds_k %||% NA_integer_, 0L)
  out$readers <- Filter(function(r) !isTRUE(r$ds_k %in% zero_k), an$readers)
  out$objects <- list()
  out$hlookups <- unname(tables)
  out$hl_inputs <- unique(ghost)
  out
}
