# Code generation: DATA step AST -> R code (a character string).
#
# L1/L2 produce a dplyr pipeline over the input (`.df`), L3 produces an explicit
# row loop over a PDV list. Expressions share one generator; only variable
# references differ by mode:
#   vec  bare column names inside dplyr verbs
#   out  `.df$x` after the pipeline (PUT text)
#   row  `pdv$x` inside the L3 loop

cmp_helper <- c(
  "=" = "sas_eq",
  "^=" = "sas_ne",
  "<" = "sas_lt",
  "<=" = "sas_le",
  ">" = "sas_gt",
  ">=" = "sas_ge"
)

new_cx <- function(mode, an) {
  cx <- new.env(parent = emptyenv())
  cx$mode <- mode
  cx$an <- an
  cx$n_guard <- 0L
  cx$n_tmp <- 0L
  cx$stages <- list()
  cx$puts <- list()
  # the generated code of each statement and its SAS line (cx_note_stmt())
  cx$stmt_code <- list()
  cx$sink <- if (is.null(an$file)) ".log" else ".fput"
  cx
}

# Records the generated code of statement `s` (a list of language objects)
# with its SAS line: a condition raised at run time without a line gets the
# line of the statement whose code made the failing call
# (stmt_line_of_calls(), run.R).  Nothing of it runs.
cx_note_stmt <- function(cx, s, code) {
  line <- s$line
  if (length(code) && is.numeric(line) && length(line) == 1L && !is.na(line)) {
    env_append(cx, "stmt_code", list(line = as.integer(line), code = code))
  }
  invisible()
}

with_mode <- function(cx, mode) {
  cx2 <- new_cx(mode, cx$an)
  cx2
}

var_lang <- function(name, cx) {
  switch(
    cx$mode,
    vec = rlang::sym(name),
    out = rlang::call2("$", rlang::sym(".df"), rlang::sym(name)),
    row = rlang::call2("$", rlang::sym("pdv"), rlang::sym(name))
  )
}

negate_if <- function(x, negate) if (isTRUE(negate)) rlang::call2("sas_not", x) else x

# Expressions -------------------------------------------------------------

# Operations whose missing result is a "generated" missing value for the
# missing-value NOTE: +, -, *, / and the unary minus.  The result of ** is not
# (SAS records the next operation again: (a ** 2) + 1 has 2 places), nor is a
# function result (abs(a) + 1: 2 places).  Inside the arguments of a function
# call nothing is skipped: every operation records its place
# (int((a - 1) / 7): 3 places).
gen_missing_node <- function(x, cx) {
  if (isTRUE(cx$fn_arg)) {
    return(FALSE)
  }
  # a constant operation folded to a missing value at compile time is a
  # missing constant: the next operation records its place (a + 1 / 0)
  if (isTRUE(x$ct$fold)) {
    return(FALSE)
  }
  x$node == "binary" && x$op %in% c("+", "-", "*", "/") || x$node == "unary" && identical(x$op, "-")
}

# Whether operator `e` follows the record rule of generated missing values:
# in a zone of plain operators (mv_zone.R), and (as before zones) in WHERE
# conditions and PROC SQL.
mvz_static <- function(e, cx) {
  identical(e$mvz, "s") ||
    (is.null(e$mvz) && (isTRUE(cx$where) || identical(cx$an$context, "sql")))
}

# Missing value literal: `.` or a special missing value.
missing_lang <- function(code) if (code == ".") NA_real_ else rlang::call2("sas_na", code)

gen_lang <- function(e, cx) ast_fold(e, function(x) gen_lang_step(x, cx))

# R's parser keeps a context stack of about 50 nested brackets.  A generated
# arithmetic tree deeper than this is evaluated in temporary columns instead;
# the columns start with a dot, so they are helper columns and never enter the
# output or the PDV-visible variable list.
deep_arith_limit <- 40L
deep_arith_parser_limit <- 100L

deep_arith_call <- function(e) {
  is.call(e) &&
    is.symbol(e[[1L]]) &&
    as.character(e[[1L]]) %in%
      c(
        "sas_add",
        "sas_sub",
        "sas_mul",
        "sas_div",
        "sas_pow",
        "sas_max_op",
        "sas_min_op"
      )
}

# TRUE when an AST contains an arithmetic chain deeper than the limit.  The
# fast IF/SELECT chain generator has no branch guard for its value
# temporaries; a deep chain goes through the guarded statement path instead.
deep_arith_ast <- function(e) {
  if (is.null(e) || !is.list(e) || is.null(e$node)) {
    return(FALSE)
  }
  stack <- vector("list", 64L)
  depth <- integer(64L)
  stack[[1L]] <- e
  top <- 1L
  while (top > 0L) {
    node <- stack[[top]]
    d <- depth[top]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (identical(node$node, "binary") && node$op %in% c("+", "-", "*", "/", "**")) {
      d <- d + 1L
      if (d > deep_arith_limit) {
        return(TRUE)
      }
    }
    ch <- expr_children(node)
    if (length(ch)) {
      k <- length(ch)
      if (top + k > length(stack)) {
        n <- max(2L * length(stack), top + k)
        length(stack) <- n
        length(depth) <- n
      }
      stack[top + seq_len(k)] <- rev(ch)
      depth[top + seq_len(k)] <- rep.int(d, k)
      top <- top + k
    }
  }
  FALSE
}

# Bottom-up, by the height from the leaves: a 200-term chain becomes a few
# temporary columns, not one column per arithmetic node.  The walk uses an
# explicit stack (post-order) so a long expression does not recurse once per
# level; children are visited left to right, preserving evaluation order.
deep_arith_split <- function(e, cx, guard = NULL) {
  if (!is.call(e)) {
    return(e)
  }
  stack <- vector("list", 64L)
  vals <- vector("list", 64L)
  top <- 1L
  vtop <- 0L
  stack[[1L]] <- list(
    e = e,
    args = NULL,
    i = 0L,
    vals = NULL,
    hs = NULL,
    stage = 0L
  )
  # The pushes are written out in the loop: a closure assigning into an
  # element of `stack` or `vals` with `<<-` copies the whole list each time.
  # A frame is stored back with `stack[top] <- list(fr)`: `stack[[top]] <- fr`
  # with a bound `fr` makes R walk the whole frame (its expression included)
  # looking for a reference cycle.  Either is quadratic in the depth.
  while (top > 0L) {
    fr <- stack[[top]]
    if (fr$stage == 0L) {
      if (!is.call(fr$e)) {
        if (vtop == length(vals)) {
          length(vals) <- 2L * length(vals)
        }
        vtop <- vtop + 1L
        vals[[vtop]] <- list(v = fr$e, h = 0L)
        stack[top] <- list(NULL)
        top <- top - 1L
        next
      }
      fr$args <- as.list(fr$e)
      if (!length(fr$args)) {
        if (vtop == length(vals)) {
          length(vals) <- 2L * length(vals)
        }
        vtop <- vtop + 1L
        vals[[vtop]] <- list(v = fr$e, h = 0L)
        stack[top] <- list(NULL)
        top <- top - 1L
        next
      }
      fr$vals <- vector("list", length(fr$args))
      names(fr$vals) <- names(fr$args)
      fr$hs <- integer(length(fr$args))
      fr$stage <- 1L
      fr$i <- 1L
      stack[top] <- list(fr)
      if (top == length(stack)) {
        length(stack) <- 2L * length(stack)
      }
      top <- top + 1L
      stack[[top]] <- list(e = fr$args[[1L]], stage = 0L)
      next
    }
    r <- vals[[vtop]]
    vals[vtop] <- list(NULL)
    vtop <- vtop - 1L
    fr$vals[fr$i] <- list(r$v)
    fr$hs[[fr$i]] <- r$h
    if (fr$i < length(fr$args)) {
      fr$i <- fr$i + 1L
      stack[top] <- list(fr)
      if (top == length(stack)) {
        length(stack) <- 2L * length(stack)
      }
      top <- top + 1L
      stack[[top]] <- list(e = fr$args[[fr$i]], stage = 0L)
      next
    }
    e2 <- as.call(fr$vals)
    h <- max(fr$hs, 0L)
    if (deep_arith_call(e2)) {
      h <- h + 1L
      if (h >= deep_arith_limit) {
        cx$n_tmp <- cx$n_tmp + 1L
        tmp <- paste0(".t", cx$n_tmp)
        val <- if (is.null(guard)) e2 else guarded_value(guard, cx, function() e2)
        add_stage(cx, "mutate", stats::setNames(list(val), tmp))
        e2 <- rlang::sym(tmp)
        h <- 0L
      }
    }
    stack[top] <- list(NULL)
    top <- top - 1L
    if (vtop == length(vals)) {
      length(vals) <- 2L * length(vals)
    }
    vtop <- vtop + 1L
    vals[[vtop]] <- list(v = e2, h = h)
  }
  vals[[vtop]]$v
}

# The call depth of generated R code (for a guard after the arithmetic split:
# deep nesting through function calls is not fixed by intermediate columns).
deep_lang_depth <- function(e) {
  if (!is.call(e)) {
    return(0L)
  }
  stack <- list(list(e = e, d = 1L))
  top <- 1L
  maxd <- 0L
  while (top > 0L) {
    x <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (x$d > maxd) {
      maxd <- x$d
    }
    if (!is.call(x$e)) {
      next
    }
    # A long arithmetic chain is one flat fold call; its operations are
    # evaluated in sequence, not as nested R calls.  Do not count them as
    # expression nesting here.
    if (is.symbol(x$e[[1L]]) && as.character(x$e[[1L]]) %in% c("sas_rt_lfold", "sas_rt_rfold")) {
      next
    }
    ch <- as.list(x$e)
    k <- length(ch)
    if (k) {
      stack[top + seq_len(k)] <- lapply(ch, function(y) list(e = y, d = x$d + 1L))
      top <- top + k
    }
  }
  maxd
}

deep_arith_final <- function(e, cx, guard, line) {
  val <- deep_arith_split(e, cx, guard)
  if (deep_lang_depth(val) > deep_arith_parser_limit) {
    abort_unsupported(
      "the generated expression is nesting deeper than R's parser limit",
      line
    )
  }
  val
}

# One node of gen_lang() (ast_fold()): unary, binary and comparison operators
# open their operands; other nodes generate their parts with gen_lang().
gen_lang_step <- function(e, cx) {
  # the constant operations of an arithmetic expression, once per expression
  # (ct_annotate())
  if ((identical(e$node, "binary") || identical(e$node, "unary")) && is.null(e$ct)) {
    e <- ct_annotate(e)
  }
  g <- function(x) gen_lang(x, cx)
  inexact <- function() if (isTRUE(cx$inexact)) list(.exact = FALSE)
  switch(
    e$node,
    method = {
      hl <- if (!identical(cx$mode, "row")) hl_table_of(cx$an, e$obj)
      if (!is.null(hl) && identical(e$method, "check") && !length(e$args)) {
        # a CHECK of a look-up table (hash_lookup_form()): its return code
        return(rlang::call2(
          "sas_rt_hash_found_rc",
          rlang::call2(
            "sas_rt_hash_lookup",
            hl_sym(e$obj),
            cg_call("list", lapply(hl$keys, var_lang, cx = cx))
          )
        ))
      }
      if (!isTRUE(cx$hoisted[[obj_site(e)]])) {
        abort_unsupported(
          paste0("a ", toupper(e$method), " method call in this position of an expression"),
          e$line
        )
      }
      rlang::call2("sas_rt_hash_rc", obj_sym(e$obj))
    },
    obj_attr = rlang::call2(
      "sas_rt_hash_num_items",
      obj_sym(e$obj),
      !!!if (!is.null(e$col)) cg_at(e$line, e$col)
    ),
    num = cg_num(e$value),
    str = if (nzchar(e$value)) e$value else " ",
    missing = missing_lang(e$code),
    var = var_lang(e$name, cx),
    array_ref = gen_array_read(e, cx),
    unary = switch(
      e$op,
      "-" = {
        # SAS records the place of a unary minus at the operand's position; the
        # minus itself is not recorded when the operand is a generated missing
        # value (gen_missing_node(): -(a + b) records the "+" only, -(a ** 2)
        # records the "**" and the minus)
        at <- if (!is.null(e$arg$col)) cg_at(e$arg$line, e$arg$col)
        if (identical(e$mvz, "m")) {
          # (a zone that can stop, mv_zone.R)
          return(ast_open(list(e$arg), function(v) {
            z <- cg_call("sas_rt_zneg", c(list(quote(.z), v[[1L]]), at, inexact()))
            if (isTRUE(e$mvz_top)) mvz_wrap(z) else z
          }))
        }
        # the minus of a generated missing value records no place in the
        # arithmetic of an assignment (a zone, mv_zone.R); elsewhere it does
        if (mvz_static(e, cx) && gen_missing_node(e$arg, cx)) {
          at <- c(at, list(.gen_a = TRUE))
        }
        # a missing constant operand is one value, not one per row: vectorised
        # code counts it once, so the step is re-run row by row for the count
        if (cx$mode != "row" && identical(ct_of(e$arg)$k, "mv") && is.null(inexact())) {
          at <- c(at, list(.exact = FALSE))
        }
        # translated code always records the place (sas_neg() fails loud
        # without one); the minus of a number constant that is not missing,
        # not 0 (the printed code would lose its sign) and not below the
        # smallest normal number is that negative number: sas_neg() of it
        # counts no missing value and returns it negated (through sas_rt_num())
        ast_open(list(e$arg), function(v) {
          if (neg_const_ok(v[[1L]])) {
            return(cg_num(-v[[1L]]))
          }
          cg_call("sas_neg", c(list(v[[1L]]), at, inexact()))
        })
      },
      "+" = ast_open(list(e$arg), function(v) {
        if (identical(e$mvz, "m") && isTRUE(e$mvz_top) && mvz_node(e$arg)) {
          mvz_wrap(v[[1L]])
        } else {
          v[[1L]]
        }
      }),
      not = ast_open(list(e$arg), function(v) rlang::call2("sas_not", v[[1L]]))
    ),
    binary = {
      pre <- gen_binary_pre(e, cx)
      if (!is.null(pre)) {
        pre
      } else {
        gen_chain_open(e, cx) %||%
          ast_open(list(e$lhs, e$rhs), function(v) gen_binary_call(e, v[[1L]], v[[2L]], cx))
      }
    },
    compare = ast_open(list(e$lhs, e$rhs), function(v) gen_compare_call(e, v[[1L]], v[[2L]])),
    chain = rlang::call2("sas_rt_chain", cg_call("list", lapply(e$args, g)), cg_val(e$ops)),
    "in" = negate_if(rlang::call2("sas_in", g(e$lhs), gen_in_values(e)), e$negate),
    between = negate_if(rlang::call2("sas_between", g(e$lhs), g(e$lo), g(e$hi)), e$negate),
    contains = negate_if(
      rlang::expr(as.numeric(sas_fn_index(!!g(e$lhs), sas_fn_trimn(!!g(e$rhs))) > 0)),
      e$negate
    ),
    is_missing = negate_if(rlang::call2("sas_fn_missing", g(e$lhs)), e$negate),
    call = gen_call(e, cx),
    omitted = quote(NULL),
    abort_unsupported(paste("expression node", e$node), e$line)
  )
}

# A binary operation folded at compile time (NA_real_, with its NOTEs), before
# its operands are generated; NULL when it is not folded.  The constant
# operations are those of ct_annotate().
gen_binary_pre <- function(e, cx) {
  k <- e$ct$k
  if (is.null(k) || k == "val" || k == "no") {
    return(NULL)
  }
  # in a WHERE condition the compile-time NOTEs of constant operations
  # are not supported
  if (isTRUE(cx$where)) {
    abort_unsupported(
      "a constant operation with a compile-time NOTE in a WHERE condition",
      e$line
    )
  }
  if (k == "unsup") {
    abort_unsupported(
      "the operator ** with an operand that is a constant operation with a missing value",
      e$line
    )
  }
  if (k == "pow") {
    # ** of two constant operands that is invalid: 0 ** n with n <= 0, a
    # negative base with a non-integer exponent, or a result too large: the
    # NOTE without a place, a missing value, no _ERROR_
    ct <- ct_diag()
    ct$notes <- c(ct$notes, "NOTE: Invalid argument(s) to the exponential operator \"**\".")
    return(NA_real_)
  }
  ct_fold_notes(e)
  NA_real_
}

# Constant operations ---------------------------------------------------------

# An arithmetic operation whose operands are constants is evaluated at
# compile time.  Constants: numeric literals, missing value literals, a signed
# constant and a valid constant operation.  A constant operation gives a
# missing value when an operand is a missing constant (the place in the
# compile-time "Missing values were generated" NOTE), when it divides by 0
# (the compile-time NOTE "Division by zero") or when its result is too large
# for a number (the compile-time NOTE "A number has become too large"); that
# missing value is again a missing constant for the operation around it
# (5 + 1 / 0: both NOTEs), and an ordinary missing operand of an operation that
# is not constant (a + 1 / 0 records the place of "+" when it runs).  A unary
# minus of a missing constant is not constant (it runs).
#
# ct_annotate() sets `ct` on every arithmetic operation of an expression
# (binary + - * / **, unary + -), each node once: list(k = "val", v = value),
# list(k = "mv", fold = TRUE, why = "mv" / "dz" / "big") (folded to a missing
# value), "pow" (an invalid ** of two constants), "unsup" (** with a folded
# operand), "no" (not constant).
ct_annotate <- function(e) ast_fold(e, ct_annotate_step)

ct_arith_ops <- c("+", "-", "*", "/", "**")

ct_no <- list(k = "no")

ct_annotate_step <- function(x) {
  if (!is.null(x$ct)) {
    return(x)
  }
  if (identical(x$node, "unary") && x$op %in% c("+", "-")) {
    return(ast_open(list(x$arg), function(v) {
      x <- ast_set(x, "arg", v[[1L]])
      a <- ct_of(x$arg)
      ast_set(
        x,
        "ct",
        if (a$k == "val") list(k = "val", v = if (x$op == "-") -a$v else a$v) else ct_no
      )
    }))
  }
  if (identical(x$node, "binary") && x$op %in% ct_arith_ops && !isTRUE(x$sc_cond)) {
    return(ast_open(list(x$lhs, x$rhs), function(v) {
      x <- ast_set(x, "lhs", v[[1L]])
      x <- ast_set(x, "rhs", v[[2L]])
      ast_set(x, "ct", ct_binary(x))
    }))
  }
  x
}

# The constant state of an operand.
ct_of <- function(x) {
  if (!is.null(x$ct)) {
    return(x$ct)
  }
  switch(
    x$node %||% "",
    num = if (is.numeric(x$value) && length(x$value) == 1L) list(k = "val", v = x$value) else ct_no,
    missing = list(k = "mv"),
    ct_no
  )
}

ct_binary <- function(x) {
  a <- ct_of(x$lhs)
  b <- ct_of(x$rhs)
  if (!a$k %in% c("val", "mv") || !b$k %in% c("val", "mv")) {
    return(ct_no)
  }
  if (x$op == "**") {
    if (a$k == "val" && b$k == "val") {
      a0 <- a$v
      b0 <- b$v
      if ((a0 == 0 && b0 <= 0) || (a0 < 0 && b0 != trunc(b0)) || is.infinite(a0^b0)) {
        return(list(k = "pow"))
      }
      return(list(k = "val", v = a0^b0))
    }
    # a missing value literal with a literal: folded; an operand folded to a
    # missing value: not supported; otherwise it runs
    if (isTRUE(x$lhs$ct$fold) || isTRUE(x$rhs$ct$fold)) {
      return(list(k = "unsup"))
    }
    lit <- c("num", "missing")
    if (x$lhs$node %in% lit && x$rhs$node %in% lit) {
      return(list(k = "mv", fold = TRUE, why = "mv"))
    }
    return(ct_no)
  }
  if (a$k == "mv" || b$k == "mv") {
    return(list(k = "mv", fold = TRUE, why = "mv"))
  }
  if (x$op == "/" && b$v == 0) {
    return(list(k = "mv", fold = TRUE, why = "dz"))
  }
  v <- switch(x$op, "+" = a$v + b$v, "-" = a$v - b$v, "*" = a$v * b$v, "/" = a$v / b$v)
  if (is.infinite(v)) {
    return(list(k = "mv", fold = TRUE, why = "big"))
  }
  if (is.na(v) || (v != 0 && abs(v) < sas_double_min)) {
    return(ct_no)
  }
  list(k = "val", v = v)
}

# The compile-time NOTEs of a constant operation folded to a missing value
# and of the folded operations inside it, outside in (the missing-value place
# of an operation before those of its operands).
ct_fold_notes <- function(e) {
  ct <- ct_diag()
  ast_fold(e, function(x) {
    why <- x$ct$why
    at <- c(x$line, x$col %||% NA_integer_)
    if (why == "mv") {
      log_place("mv.compile", at = at)
    } else {
      at <- log_place_check(at)
      ct$notes <- c(ct$notes, ct_fold_note(why, at))
    }
    kids <- if (identical(x$node, "binary")) list(x$lhs, x$rhs) else list()
    kids <- kids[vapply(kids, function(k) isTRUE(k$ct$fold), NA)]
    if (length(kids)) ast_open(kids, function(v) NULL)
  })
  invisible()
}

ct_fold_note <- function(why, at) {
  line <- as.integer(at[[1L]])
  col <- as.integer(if (is.na(at[[2L]])) 0L else at[[2L]])
  if (why == "dz") {
    return(sprintf(
      "NOTE: Division by zero detected during the compilation phase, detected at line %d column %d.",
      line,
      col
    ))
  }
  c(
    sprintf(
      "NOTE: A number has become too large during the compilation phase, detected at line %d column %d.",
      line,
      col
    ),
    "      The number is >1.80E+308 or <-1.80E+308."
  )
}

# The call of a binary operation on the generated operands `a` and `b`.
gen_binary_call <- function(e, a, b, cx) {
  arith <- e$op %in% c("+", "-", "*", "/", "**")
  fun <- switch(
    e$op,
    "/" = "sas_div",
    "**" = "sas_pow",
    "||" = "sas_concat",
    and = "sas_and",
    or = "sas_or",
    min = "sas_min_op",
    max = "sas_max_op",
    NA_character_
  )
  at <- if (arith && !is.null(e$col)) cg_at(e$line, e$col)
  # vectorised code evaluates guarded expressions for every row, so the
  # missing-value counts there are not exact (the engine re-runs as L3)
  if (arith && isTRUE(cx$inexact)) {
    at <- c(at, list(.exact = FALSE))
  }
  # an operand that is a generated missing value (gen_missing_node()): its place
  # was already recorded and +, -, *, / do not record another one (a + b + c with
  # b missing: 1 place; (a + b) / 3: 1 place).  ** always records its place,
  # also for a generated operand ((a + b) ** 2: 2 places).
  if (identical(e$mvz, "m") && e$op %in% mvz_bin_ops) {
    # an operator of a zone that can stop (mv_zone.R)
    ck <- mvz_checks(e)
    call <- cg_call(
      "sas_rt_zop",
      c(
        list(
          quote(.z),
          mvz_operand(e$lhs, a, cx, first = isTRUE(e$mvz_left)),
          mvz_operand(e$rhs, b, cx, first = FALSE),
          e$op
        ),
        if (!is.null(e$col)) cg_at(e$line, e$col),
        list(.jl = ck$jl, .jr = ck$jr),
        if (isTRUE(cx$inexact)) list(.exact = FALSE)
      )
    )
    return(if (isTRUE(e$mvz_top)) mvz_wrap(call) else call)
  }
  # the record rule of generated missing values holds in the arithmetic of an
  # assignment (a zone, mv_zone.R); elsewhere every operation records its
  # place when an operand is missing
  if ((is.na(fun) || fun == "sas_div") && length(at) && mvz_static(e, cx)) {
    if (gen_missing_node(e$lhs, cx)) {
      at <- c(at, list(.gen_a = TRUE))
    }
    if (gen_missing_node(e$rhs, cx)) at <- c(at, list(.gen_b = TRUE))
  }
  if (isTRUE(e$sc_cond)) {
    return(gen_logic_lang(e$op, a, b, cx))
  }
  # with a place (or another execution argument): the place-recording
  # form of the operator; without one the public function (values.R)
  if (length(at) && (is.na(fun) || fun %in% c("sas_div", "sas_pow"))) {
    # the public operator with the place arguments (the same kernel as
    # the public arithmetic operators: values.R)
    if (is.na(fun)) {
      fun <- c("+" = "sas_add", "-" = "sas_sub", "*" = "sas_mul")[[e$op]]
    }
    return(cg_call(fun, c(list(a, b), at)))
  }
  if (is.na(fun)) {
    fun <- c("+" = "sas_add", "-" = "sas_sub", "*" = "sas_mul")[[e$op]]
  }
  cg_call(fun, list(a, b))
}

# TRUE when a call of a function of the policy table may be written as the
# direct call of its sas_fn_* wrapper instead of fn_call(): DATA step code
# (not PROC SQL), exact counts (not guarded vectorised code), SAS arguments by
# position only (none named, none empty).  Every sas_fn_* wrapper takes the
# place `.at`; it then runs the policy step of fn_call() on the same
# arguments (fn_layer_call() -> fcall_args()).  The calls left to
# fn_call(): PROC SQL, guarded vectorised code (`.exact = FALSE`) and
# calls with a named or an empty argument (YRDIF with the AGE basis passes
# `.whole`).
fn_direct_ok <- function(e, args, in_sql, inexact) {
  if (in_sql || !is.null(inexact) || !e$name %in% names(fn_policy)) {
    return(FALSE)
  }
  if (
    is.null(fn_layer_info[[e$name]]) || !identical(fn_r_name(e$name), paste0("sas_fn_", e$name))
  ) {
    return(FALSE)
  }
  if (!is.null(names(args)) && any(nzchar(names(args)))) {
    return(FALSE)
  }
  !any(vapply(args, function(a) is.null(a) || identical(a, quote(expr = )), NA))
}

gen_compare_call <- function(e, a, b) {
  if (!is.null(e$sql_trunc)) {
    # PROC SQL EQT ...: a column without its trailing blanks (join criteria)
    # or padded to its length (sql_runtime.R)
    tr <- function(x, val, len) {
      if (identical(x$node, "var")) {
        rlang::call2("sql_trunc_operand", val, e$sql_trunc, len, e$line %||% NA)
      } else {
        val
      }
    }
    return(rlang::call2(
      cmp_helper[[e$op]],
      tr(e$lhs, a, e$lhs_len),
      tr(e$rhs, b, e$rhs_len),
      colon = TRUE
    ))
  }
  if (isTRUE(e$colon)) {
    return(rlang::call2(cmp_helper[[e$op]], a, b, colon = TRUE))
  }
  rlang::call2(cmp_helper[[e$op]], a, b)
}

# Long chains of one operator family ----------------------------------------

# A chain of at least gen_chain_min binary operations, each the left (or each
# the right) operand of the next, is generated as one fold
# (sas_rt_lfold() / sas_rt_rfold()) instead of thousands of nested calls,
# which R evaluates recursively.  The fold evaluates the operands and applies
# the operations in the order of the nested calls, each operation with the
# call (and place) it would have had, its accumulated operand as `.sas_acc`.
gen_chain_min <- 64L

gen_chainable <- function(x) {
  is.list(x) &&
    identical(x$node, "binary") &&
    x$op %in% c("+", "-", "*", "/", "||", "min", "max") &&
    !isTRUE(x$sc_cond) &&
    !isTRUE(x$ct$fold)
}

gen_chain_open <- function(e, cx) {
  if (isTRUE(cx$where) || !gen_chainable(e)) {
    return(NULL)
  }
  left <- gen_chainable(e$lhs)
  if (!left && !gen_chainable(e$rhs)) {
    return(NULL)
  }
  side <- if (left) "lhs" else "rhs"
  # the operations whose `side` operand is the next one (that operand cannot
  # be folded at compile time: it is an operation itself); the last one of
  # the chain is generated as an operand
  m <- 0L
  x <- e
  while (gen_chainable(x[[side]]) && m < gen_chain_min) {
    m <- m + 1L
    x <- x[[side]]
  }
  if (m < gen_chain_min) {
    return(NULL)
  }
  # an operator of a zone that can stop (mv_zone.R) is not folded: its calls
  # nest (sas_rt_zop()), up to a depth R evaluates safely
  if (identical(e$mvz, "m")) {
    if (mvz_depth(e) > mvz_depth_max) {
      abort_unsupported(
        "a chain of more operations than supported in arithmetic whose missing-value places stop it",
        e$line
      )
    }
    return(NULL)
  }
  nodes <- vector("list", 2L * gen_chain_min)
  m <- 0L
  x <- e
  while (gen_chainable(x[[side]])) {
    m <- m + 1L
    if (m > length(nodes)) {
      length(nodes) <- 2L * m
    }
    nodes[m] <- list(x)
    x <- x[[side]]
  }
  nodes <- nodes[seq_len(m)]
  other <- if (left) "rhs" else "lhs"
  if (left) {
    # operands: the innermost operation, then the right operands from the
    # inside out
    kids <- c(list(x), lapply(rev(nodes), `[[`, other))
    return(ast_open(kids, function(v) {
      ops <- rev(nodes)
      steps <- vector("list", m)
      for (k in seq_len(m)) {
        steps[k] <- list(gen_binary_call(ops[[k]], quote(.sas_acc), v[[k + 1L]], cx))
      }
      gen_lfold_chunks(v[[1L]], steps)
    }))
  }
  # operands: the left operands from the outside in, then the innermost
  # operation
  kids <- c(lapply(nodes, `[[`, other), list(x))
  ast_open(kids, function(v) {
    steps <- vector("list", m)
    for (k in seq_len(m)) {
      steps[k] <- list(gen_binary_call(nodes[[k]], quote(.sas_lhs), quote(.sas_acc), cx))
    }
    gen_rfold_chunks(v, steps)
  })
}

# Folds of more than gen_chain_chunk operations hold them in groups of
# gen_chain_chunk (`list(...)` calls that the fold splices): a call with
# thousands of arguments is walked in quadratic time by some callers (e.g.
# dplyr's expansion of pick()), and nested folds made the layout of the
# script quadratic.  The operands of a right fold are grouped the same way
# (c() of list() calls, evaluated in order).
gen_chain_chunk <- 128L

gen_chain_groups <- function(x) {
  n <- length(x)
  if (n <= gen_chain_chunk) {
    return(x)
  }
  lapply(seq.int(1L, n, by = gen_chain_chunk), function(a) {
    cg_call("list", x[a:min(n, a + gen_chain_chunk - 1L)])
  })
}

gen_lfold_chunks <- function(init, steps) {
  rlang::call2("sas_rt_lfold", init, !!!gen_chain_groups(steps))
}

gen_rfold_chunks <- function(ops, steps) {
  ops <- if (length(ops) <= gen_chain_chunk) {
    cg_call("list", ops)
  } else {
    cg_call("c", gen_chain_groups(ops))
  }
  rlang::call2("sas_rt_rfold", ops, !!!gen_chain_groups(steps))
}

gen_in_values <- function(e) {
  vals <- unlist(
    lapply(e$items, function(it) {
      switch(
        it$node,
        num = list(cg_num(it$value)),
        str = list(it$value),
        missing = list(missing_lang(it$code)),
        range = {
          if (it$to - it$from > 10000) {
            abort_unsupported("IN range wider than 10000 values", e$line)
          }
          lapply(seq(it$from, it$to), function(v) cg_num(as.numeric(v)))
        }
      )
    }),
    recursive = FALSE
  )
  cg_call("c", vals)
}

at_code <- function(e) {
  sprintf(", .at = c(%dL, %dL)", as.integer(e$line), as.integer(e$col %||% NA_integer_))
}

# AND / OR ------------------------------------------------------------------

# In the condition of an IF statement (IF-THEN, subsetting IF) the right
# operand of AND / OR is not evaluated when the left one decides the result
# (no NOTE, no _ERROR_, no missing-value place); LAG and DIF calls in it still
# run on every evaluation (their queues are updated).  This holds for the AND /
# OR operators reached from the top of the condition through AND / OR only
# (sc_cond()).  Elsewhere (an assignment: `r = a & not b ** c` with a = 0 writes
# the NOTE of **) both operands are evaluated.
# A right operand without such effects keeps the plain call (sas_and()).
# Otherwise the right operand becomes a function of the rows to evaluate
# (sas_and()/sas_or() with a function right operand): in vectorised code its
# column references are subset to
# those rows; its LAG / DIF calls are evaluated before, on every row, and
# passed in.  WHERE conditions and PROC SQL keep the plain call.
gen_logic_lang <- function(op, a, b, cx) {
  plain <- rlang::call2(if (op == "and") "sas_and" else "sas_or", a, b)
  if (isTRUE(cx$where) || identical(cx$an$context, "sql") || sc_effect_free(b)) {
    return(plain)
  }
  cols <- if (cx$mode == "vec") unique(c(cx$an$order, names(cx$an$info))) else character()
  # vectorised code that depends on the row positions cannot be subset
  if (cx$mode != "row" && sc_positional(b)) {
    return(plain)
  }
  cx$n_sc <- (cx$n_sc %||% 0L) + 1L
  i_sym <- rlang::sym(paste0(".i", cx$n_sc))
  p_sym <- rlang::sym(paste0(".p", cx$n_sc))
  pre <- list()
  sub <- cx$mode != "row"
  walk <- function(x) {
    if (is.symbol(x)) {
      if (sub && as.character(x) %in% cols) {
        return(rlang::call2("[", x, i_sym))
      }
      return(x)
    }
    if (!is.call(x)) {
      return(x)
    }
    head <- x[[1]]
    if (is.symbol(head) && as.character(head) %in% sc_lag_calls) {
      pre[[length(pre) + 1L]] <<- x
      ref <- rlang::call2("[[", p_sym, length(pre))
      return(if (sub) rlang::call2("[", ref, i_sym) else ref)
    }
    if (identical(head, as.name("function"))) {
      x[[3]] <- walk(x[[3]])
      return(x)
    }
    if (sub && identical(head, as.name("$")) && identical(x[[2]], as.name(".df"))) {
      return(rlang::call2("[", x, i_sym))
    }
    if (length(x) > 1L) {
      for (k in 2:length(x)) {
        if (!is.null(x[[k]]) && !rlang::is_missing(x[[k]])) x[[k]] <- walk(x[[k]])
      }
    }
    x
  }
  body <- walk(b)
  formals <- if (length(pre)) {
    stats::setNames(as.pairlist(alist(,)), c(as.character(i_sym), as.character(p_sym)))
  } else {
    stats::setNames(as.pairlist(alist(,)[1]), as.character(i_sym))
  }
  # (the fourth element, the srcref, is NULL as in parsed code)
  # in parentheses: deparse() writes a function literal inside a formula (the
  # arms of case_when()) in prefix form otherwise
  fn <- rlang::call2("(", as.call(list(as.name("function"), formals, body, NULL)))
  args <- c(list(a, fn), if (length(pre)) list(cg_call("list", pre)))
  cg_call(if (op == "and") "sas_and" else "sas_or", args)
}

# The generated value `x` as a branch of sas_if_else() / sas_select(),
# evaluated on the rows of its branch only (the columns it names are subset):
# `x` itself.
# NULL when `x` cannot be subset: it depends on the row positions
# (dplyr::n() ...), calls LAG / DIF (their queues advance on the rows where
# the statement runs), reads a hash object or draws random numbers.
mask_rows_lang <- function(x, cx) {
  if (!is.call(x) && !is.symbol(x)) {
    return(x)
  }
  if (sc_positional(x) || mask_blocked(x)) {
    return(NULL)
  }
  x
}

# The chain of the arms `conds` ~ `vals` (generated code) as sas_if_else()
# or, for a SELECT group (`select`), sas_select(); `default` (NULL: none) is
# `.else` / `.otherwise` (the variable itself for an IF without ELSE: the
# rows no branch takes keep its value).  `sel`: the SELECT expression of the
# value form (`.x`), `conds` then being the lists of WHEN values.
case_call <- function(conds, vals, default = NULL, select = FALSE, sel = NULL, at = NULL) {
  lhs <- if (is.null(sel)) {
    conds
  } else {
    lapply(conds, function(w) if (length(w) == 1L) w[[1L]] else cg_call("c", w))
  }
  arms <- unname(Map(function(c, v) rlang::call2("~", c, v), lhs, vals))
  tail <- if (!is.null(default)) {
    stats::setNames(list(default), if (select) ".otherwise" else ".else")
  }
  args <- c(
    if (!is.null(sel)) list(.x = sel),
    arms,
    tail,
    if (isTRUE(select)) at
  )
  cg_call(
    if (select) "sas_select" else "sas_if_else",
    args
  )
}

# The compile-time diagnostics (ct_diag(): compile-phase NOTEs, conversion
# and missing-value places) before a generation that may be discarded and
# redone (the masked attempts below): restored before the generation is
# redone, so each diagnostic is recorded once.
ct_snapshot <- function() as.list(ct_diag(), all.names = TRUE)

ct_restore <- function(snap) {
  ct <- ct_diag()
  rm(list = setdiff(ls(ct, all.names = TRUE), names(snap)), envir = ct)
  list2env(snap, envir = ct)
  invisible()
}

# A generated value without a run-time effect (sc_effect_free()), also inside
# the character conversion of an assignment (sas_as_char() writes no NOTE).
if_effect_free <- function(x) {
  if (is.call(x) && identical(x[[1]], as.name("sas_as_char"))) {
    return(if_effect_free(x[[2]]))
  }
  sc_effect_free(x)
}

# A call in `x` that keeps it from being subset to some rows (mask_rows_lang()).
mask_blocked <- function(x) {
  if (!is.call(x)) {
    return(FALSE)
  }
  # no blocking name anywhere in `x` (all.names(), in C, sees every name the
  # walk below can): nothing to walk
  nm <- all.names(x)
  if (
    !any(
      nm %in%
        sc_lag_calls |
        startsWith(nm, "sas_rt_hash") |
        grepl("^sas_(fn|rt)_(ran|rand|streaminit)", nm)
    )
  ) {
    return(FALSE)
  }
  mask_blocked_walk(x)
}

mask_blocked_walk <- function(x) {
  if (!is.call(x)) {
    return(FALSE)
  }
  head <- x[[1]]
  if (is.symbol(head)) {
    h <- as.character(head)
    # (random-number functions advance a stream per call: none is supported
    # yet, and they stay over every row until one is measured under IF)
    if (
      h %in%
        sc_lag_calls ||
        startsWith(h, "sas_rt_hash") ||
        grepl("^sas_(fn|rt)_(ran|rand|streaminit)", h)
    ) {
      return(TRUE)
    }
  }
  for (a in as.list(x)[-1]) {
    if (!rlang::is_missing(a) && mask_blocked_walk(a)) {
      return(TRUE)
    }
  }
  FALSE
}

# The condition `e` of an IF statement with its AND / OR operators that
# short-circuit marked (field sc_cond).
sc_cond <- function(e) {
  if (is.null(e) || !identical(e$node, "binary") || !e$op %in% c("and", "or")) {
    return(e)
  }
  e$sc_cond <- TRUE
  e$lhs <- sc_cond(e$lhs)
  e$rhs <- sc_cond(e$rhs)
  e
}

# LAG / DIF in generated code (row loop and vectorised).
sc_lag_calls <- c(
  "sas_rt_lag",
  "sas_rt_dif",
  "sas_fn_lag",
  "sas_fn_dif"
)

# A number constant whose unary minus is the constant negated (gen_lang()).
neg_const_ok <- function(b) {
  is.double(b) &&
    length(b) == 1L &&
    is.null(attributes(b)) &&
    is.finite(b) &&
    abs(b) >= sas_double_min &&
    abs(b) <= .Machine$double.xmax
}

# Calls without a run-time effect (NOTE, _ERROR_, missing-value place): the
# comparisons and logic, missing-value literals; LAG / DIF run anyway.
sc_free_calls <- c(
  unname(cmp_helper),
  "sas_rt_chain",
  "sas_not",
  "sas_and",
  "sas_or",
  "sas_true",
  "sas_in",
  "sas_between",
  "sas_fn_missing",
  "sas_na",
  "(",
  "!",
  "-",
  "c",
  "list",
  "$",
  sc_lag_calls
)

sc_effect_free <- function(x) {
  if (!is.call(x)) {
    return(TRUE)
  }
  head <- x[[1]]
  if (!is.symbol(head) || !as.character(head) %in% sc_free_calls) {
    return(FALSE)
  }
  if (as.character(head) %in% sc_lag_calls) {
    return(TRUE)
  }
  all(vapply(as.list(x)[-1], sc_effect_free, logical(1)))
}

# Generated vectorised code that depends on the row positions (dplyr::n(),
# dplyr::row_number() ...): a namespaced call.
sc_positional <- function(x) {
  # no `::` anywhere in `x` (all.names(), in C, sees every call the walk
  # below can): no namespaced call
  if (!is.call(x) || !"::" %in% all.names(x)) {
    return(FALSE)
  }
  sc_positional_walk(x)
}

sc_positional_walk <- function(x) {
  if (!is.call(x)) {
    return(FALSE)
  }
  if (identical(x[[1]], as.name("::"))) {
    return(TRUE)
  }
  if (is.call(x[[1]]) && identical(x[[1]][[1]], as.name("::"))) {
    return(TRUE)
  }
  any(vapply(as.list(x), sc_positional_walk, logical(1)))
}

fmt_lang <- function(fmt) cg_val(fmt[c("name", "w", "d", "char", "text")])

# The format of PUT() or INPUT() as its SAS text ("yymmdd10.") when the
# function layer parses that text into exactly the specification `fmt`
# (fn_layer_fmt(): the parse is cached), so the call gets the same
# specification; the specification itself (fmt_lang()) otherwise.
fmt_text_lang <- function(fmt) {
  spec <- fmt[c("name", "w", "d", "char", "text")]
  t <- fmt$text
  if (is.character(t) && length(t) == 1L && !is.na(t) && nzchar(trimws(t))) {
    parsed <- tryCatch(
      fn_layer_ok$fmt_text[[t]] %||% fn_layer_fmt_parse(t),
      error = function(err) NULL
    )
    if (identical(parsed, spec)) {
      return(t)
    }
  }
  cg_val(spec)
}

# VNAME(), VLENGTH() ... : compile-time facts about a variable (or an array element).
gen_var_info <- function(e, cx) {
  an <- cx$an
  a <- e$args[[1]]
  info_of <- function(v) {
    inf <- an$info[[v]]
    fmt <- an$formats[[v]]
    char <- identical(inf$type, "char")
    # a numeric variable reports its storage length (LENGTH / ATTRIB or the input
    # data set), 8 by default
    len <- if (char) inf$len else vctrs::vec_cast(an$numlen[[v]] %||% 8L, integer())
    fmt_text <- if (!is.null(fmt)) {
      toupper(fmt$text)
    } else if (char) {
      paste0("$", len, ".")
    } else {
      "BEST12."
    }
    switch(
      e$name,
      vname = inf$disp %||% v,
      vlength = cg_num(as.numeric(len)),
      vtype = if (char) "C" else "N",
      vlabel = if (!is.na(an$labels[v] %|NA|% NA)) an$labels[[v]] else (inf$disp %||% v),
      vformat = fmt_text,
      vformatn = if (!is.null(fmt)) {
        toupper(paste0(if (fmt$char) "$", fmt$name))
      } else if (char) {
        "$"
      } else {
        "BEST"
      },
      vformatw = cg_num(as.numeric(
        if (!is.null(fmt) && !is.na(fmt$w)) {
          fmt$w
        } else if (char) {
          len
        } else {
          12
        }
      )),
      vformatd = cg_num(as.numeric(if (!is.null(fmt) && !is.na(fmt$d)) fmt$d else 0)),
      vinformat = if (char) paste0("$", len, ".") else "BEST32.",
      # VVALUE: the formatted value; a numeric one keeps the blanks the
      # format writes before it (BEST12. without a format)
      vvalue = rlang::call2(
        "sas_fn_trimn",
        cg_call(
          if (char) "sas_rt_put_value" else "sas_rt_put_fvalue",
          c(
            list(var_lang(v, cx)),
            if (!is.null(fmt) || !char) list(if (!is.null(fmt)) fmt_lang(fmt))
          )
        )
      )
    )
  }
  if (a$node == "var") {
    return(info_of(a$name))
  }
  arr <- an$arrays[[a$name]]
  if (arr$temporary) {
    abort_unsupported(paste0(toupper(e$name), " of a temporary array element"), e$line)
  }
  if (cx$mode != "row") {
    abort_unsupported("array reference in vectorised code", e$line)
  }
  idx <- rlang::call2(
    "sas_rt_idx",
    gen_lang(a$index[[1]], cx),
    as.integer(arr$lo),
    as.integer(arr$dim)
  )
  if (e$name == "vvalue") {
    # (a numeric element: its blanks before the value are not implemented)
    if (!all(vapply(arr$elems, function(v) identical(an$info[[v]]$type, "char"), NA))) {
      abort_unsupported("VVALUE of an element of a numeric array", e$line)
    }
    return(rlang::expr(sas_fn_trimn(sas_rt_put_value(!!gen_array_lang(a, cx)))))
  }
  rlang::call2("[", cg_call("c", lapply(arr$elems, info_of)), idx)
}

gen_call <- function(e, cx) {
  # the arguments are generated in function-argument context (gen_missing_node())
  old_fn_arg <- cx$fn_arg
  cx$fn_arg <- TRUE
  on.exit(cx$fn_arg <- old_fn_arg, add = TRUE)
  g <- function(x) gen_lang(x, cx)
  inexact <- if (isTRUE(cx$inexact)) list(.exact = FALSE)
  if (e$name %in% c("dim", "lbound", "hbound")) {
    arr <- cx$an$arrays[[e$args[[1]]$name]]
    # the n-th dimension of a multi-dimensional array (the first by default)
    n <- e$bound_dim %||% 1L
    size <- if (length(arr$dims) > 1L) arr$dims[n] else arr$dim
    lo <- if (length(arr$dims) > 1L) arr$los[n] else arr$lo
    return(switch(
      e$name,
      dim = cg_num(as.numeric(size)),
      lbound = cg_num(as.numeric(lo)),
      hbound = cg_num(as.numeric(lo + size - 1L))
    ))
  }
  if (e$name %in% c("floor", "int", "ceil") && length(e$args) == 1L && is_yrdif_age(e$args[[1]])) {
    # FLOOR, INT or CEIL of YRDIF(..., 'AGE'): exact on a stand-in with the
    # sign and whole part of the age, whose last bits are not exact
    # (sas_fn_yrdif(.whole = TRUE))
    e$args[[1]]$age_whole <- TRUE
  }
  if (e$name %in% var_info_fns) {
    return(gen_var_info(e, cx))
  }
  if (e$name == "put") {
    return(cg_call(
      "sas_fn_put",
      c(list(g(e$args[[1]]), fmt_text_lang(e$fmt)), if (!is.null(e$align)) list(align = e$align))
    ))
  }
  if (e$name == "input") {
    return(cg_call(
      "sas_fn_input",
      c(
        list(g(e$args[[1]]), fmt_text_lang(e$fmt)),
        if (nzchar(e$qq)) list(qq = e$qq),
        if (cx$mode == "row" && !is.null(e$col)) cg_at(e$line, e$col)
      )
    ))
  }
  if (e$name == "exist") {
    # EXIST(member <, type>): the generated DATA step environment carries the
    # WORK library (`work`, see engine_eval()); SASHELP from the store of R/sashelp.R
    a2 <- if (length(e$args) > 1) g(e$args[[2]]) else quote(NULL)
    return(rlang::call2("sas_rt_exist", g(e$args[[1]]), a2, rlang::sym("work")))
  }
  args <- unlist(
    lapply(e$args, function(a) {
      if (a$node == "of") lapply(a$vars, var_lang, cx = cx) else list(g(a))
    }),
    recursive = FALSE
  )
  if (!is.null(e$lag)) {
    x <- args[[1]]
    n <- as.integer(e$lag$n)
    # LAG of a character value: the queue starts with blanks of the length of
    # the argument
    len <- if (e$lag$kind == "lag") {
      ty <- tryCatch(expr_type(e$args[[1]], cx$an), error = function(err) NULL)
      if (identical(ty$type, "char") && is.numeric(ty$len)) list(length = as.integer(ty$len))
    }
    if (cx$mode == "row") {
      if (e$lag$kind == "lag") {
        return(cg_call(
          "sas_rt_lag",
          c(list(rlang::sym(".lags"), paste0("site", e$site), x, n), len)
        ))
      }
      # the place of the call for the data error of a difference too large
      return(cg_call(
        "sas_rt_dif",
        c(
          list(rlang::sym(".lags"), paste0("site", e$site), x, n),
          if (!is.null(e$col)) cg_at(e$line, e$col)
        )
      ))
    }
    run <- cx$run_guard
    if (!is.null(run)) {
      # under IF: the queue holds the values of the rows where the call runs
      if (e$lag$kind == "lag") {
        return(cg_call(
          "sas_fn_lag",
          c(list(x, n), len, list(.when = rlang::sym(run)))
        ))
      }
      return(rlang::call2("sas_fn_dif", x, n, .when = rlang::sym(run)))
    }
    if (e$lag$kind == "lag") {
      return(cg_call("sas_fn_lag", c(list(x, n), len)))
    }
    return(rlang::call2("sas_fn_dif", x, n))
  }
  args <- chr_arg_gates(e, args, cx)
  if (isTRUE(cx$where) && e$name == "substr") {
    # an invalid SUBSTR position in WHERE makes the row false; the wrapper
    # returns a missing value for that position (the DATA step keeps the row)
    return(cg_call(
      "sas_fn_substr",
      c(args, list(.where = TRUE), if (!is.null(e$col)) cg_at(e$line, e$col))
    ))
  }
  in_sql <- identical(cx$an$context, "sql")
  if (!is.null(e$age_whole)) {
    args <- c(args, list(.whole = TRUE))
  }
  if (e$name == "symget") {
    at <- if (!is.null(e$col) && cx$mode == "row") cg_at(e$line, e$col) else list()
    return(cg_call(
      "sas_rt_symget",
      c(args, list(rlang::sym(".symtab")), at)
    ))
  }
  if (fn_direct_ok(e, args, in_sql, inexact)) {
    # the wrapper itself: it runs the same policy step as fn_call()
    # (fn_layer_call(), zzz_fn_layer.R) with the place `.at`
    return(cg_call(fn_r_name(e$name), c(args, if (!is.null(e$col)) cg_at(e$line, e$col))))
  }
  if (e$name %in% names(fn_policy) && (!is.null(e$col) || in_sql)) {
    # missing / invalid arguments: log NOTEs and _ERROR_ (fn_policy.R).
    # In PROC SQL the expressions carry no line/column; the invalid-argument
    # NOTE of PROC SQL does not use them either (diag.R).
    return(cg_call(
      "fn_call",
      c(
        list(e$name, rlang::sym(fn_r_name(e$name))),
        args,
        if (!is.null(e$col)) cg_at(e$line, e$col),
        inexact
      )
    ))
  }
  # cvt_c2n is an internal conversion: its place is known in every mode (a
  # vectorised run must not emit the message without one, even when the run's
  # notes are discarded before the row-by-row rerun).
  at <- if (
    e$name %in% err_fns && !is.null(e$col) && (cx$mode == "row" || identical(e$name, "cvt_c2n"))
  ) {
    cg_at(e$line, e$col)
  }
  if (!is.null(e$prx_site) && !is.null(e$col)) {
    # PRXPARSE of a constant pattern: its call site (sas_fn_prxparse()), in
    # every mode (an unrolled loop repeats the call of one site)
    at <- list(
      .at = rlang::call2(
        "c",
        as.integer(e$line),
        as.integer(e$col),
        as.integer(e$prx_site)
      )
    )
  }
  if (e$name %in% c("catx", "cat", "cats", "catt")) {
    len <- e$buf_len
    if (is.null(len)) {
      len <- if (isTRUE(cx$where) && identical(e$name, "catx")) 200L else 32767L
    }
    len_at <- c(at, list(.len = as.integer(len)))
    at <- len_at
    if (isTRUE(e$buf_self)) {
      at <- c(at, list(.self = TRUE))
    }
  }
  if (e$name %in% mv_note_fns && !is.null(e$col) && length(args) > 0) {
    # count missing arguments once, then call with the evaluated arguments
    mv <- cg_call(
      "sas_rt_mv_args",
      c(list(rlang::call2("c", as.integer(e$line), as.integer(e$col))), args, inexact)
    )
    return(rlang::call2(
      "do.call",
      rlang::sym(fn_r_name(e$name)),
      if (length(at)) rlang::call2("c", mv, cg_call("list", at)) else rlang::call2("c", mv)
    ))
  }
  out <- cg_call(fn_r_name(e$name), c(args, at))
  if (e$name %in% mv_result_fns && !is.null(e$col)) {
    out <- cg_call(
      "sas_rt_mv_res",
      c(list(out, rlang::call2("c", as.integer(e$line), as.integer(e$col))), inexact)
    )
  }
  out
}

# Whether node `e` is YRDIF(start, end, 'AGE') with the basis a literal (any
# case, blanks around it) or omitted (AGE is the default basis).
is_yrdif_age <- function(e) {
  if (!identical(e$node, "call") || !identical(e$name, "yrdif") || !is.null(e$lag)) {
    return(FALSE)
  }
  n <- length(e$args)
  if (n == 2L) {
    return(all(vapply(e$args, function(a) !identical(a$node, "of"), NA)))
  }
  n == 3L &&
    identical(e$args[[3]]$node, "str") &&
    identical(toupper(trimws(e$args[[3]]$value)), "AGE") &&
    !identical(e$args[[1]]$node, "of") &&
    !identical(e$args[[2]]$node, "of")
}

# Character arguments with bytes outside ASCII (sas_rt_chr_arg()): every function
# except the case and length functions.  Arguments known to be numeric are
# not checked.
chr_arg_gates <- function(e, args, cx) {
  return(args)
  if (
    e$name %in%
      chr_wide_ok_fns &&
      !(e$name %in% chr_wide_data_fns && identical(cx$an$context, "sql"))
  ) {
    return(args)
  }
  nodes <- unlist(
    lapply(e$args, function(a) {
      if (a$node == "of") lapply(a$vars, function(v) list(node = "var", name = v)) else list(a)
    }),
    recursive = FALSE
  )
  # no node per argument: every argument is checked
  if (length(nodes) != length(args)) {
    nodes <- vector("list", length(args))
  }
  line <- if (is.null(e$line)) NULL else as.integer(e$line)
  exact <- if (isTRUE(cx$inexact)) list(.exact = FALSE)
  for (k in seq_along(args)) {
    a <- args[[k]]
    if (
      is.null(a) ||
        identical(a, quote(expr = )) ||
        is.numeric(a) ||
        (is.character(a) && !any(chr_wide(a)))
    ) {
      next
    }
    ty <- if (is.null(nodes[[k]])) {
      NA_character_
    } else {
      tryCatch(expr_type(nodes[[k]], cx$an)$type, error = function(err) NA_character_)
    }
    if (identical(ty, "num")) {
      next
    }
    args[k] <- list(cg_call(
      "sas_rt_chr_arg",
      c(list(a, e$name), if (length(line)) list(.line = line), exact)
    ))
  }
  args
}

# Can evaluating this expression raise a SAS data error (sets _ERROR_)?
expr_may_error <- function(e) {
  if (is.null(e)) {
    return(FALSE)
  }
  hit <- FALSE
  walk_expr(e, function(x) {
    if (x$node == "call" && (x$name %in% err_fns || x$name %in% names(fn_policy))) {
      hit <<- TRUE
    }
    if (x$node == "binary" && x$op %in% c("/", "**", "*", "+", "-")) hit <<- TRUE
  })
  hit
}

stmt_may_error <- function(s) {
  if (s$stmt %in% c("input", "substr_assign")) {
    return(TRUE)
  }
  # an invalid POINT= observation number sets _ERROR_
  if (identical(s$stmt, "set") && !is.null(s$point)) {
    return(TRUE)
  }
  any(vapply(Filter(Negate(is.null), stmt_exprs(s)), expr_may_error, logical(1)))
}

gen_array_lang <- function(e, cx, idx = NULL) {
  if (cx$mode != "row") {
    abort_unsupported("array reference in vectorised code", e$line)
  }
  arr <- cx$an$arrays[[e$name]]
  idx <- idx %||% gen_array_idx(e, cx)
  if (arr$temporary) {
    rlang::call2("[", rlang::sym(paste0(".ta_", arr$name)), idx)
  } else {
    rlang::call2(
      "[[",
      rlang::sym("pdv"),
      rlang::call2("[", rlang::sym(paste0(".arr_", arr$name)), idx)
    )
  }
}

# The literal value of element `k` of a temporary array, in the R form the
# generated code uses (characters padded to the array's length).
array_temp_elem_lang <- function(arr, k) {
  v <- if (!is.null(arr$init) && k <= length(arr$init)) arr$init[[k]] else NULL
  if (identical(arr$type, "char")) {
    s <- if (is.character(v) && length(v) == 1L) v else ""
    return(char_const_lang(s, arr$len))
  }
  cg_num(if (is.numeric(v) && length(v) == 1L) v else NA_real_)
}

# An array reference in a read position: dynamic reads of a read-only
# temporary array or a non-temporary array call the public sas_array(); write
# targets, PUT items, the VNAME family and references with another forced
# reason keep the internal path.
gen_array_read <- function(e, cx) {
  arr <- cx$an$arrays[[e$name]]
  if (!isTRUE(e$sas_array) || is.null(arr)) {
    return(gen_array_lang(e, cx))
  }
  dims <- if (length(arr$dims)) arr$dims else arr$dim
  lower <- if (length(arr$dims)) arr$los else arr$lo
  elems <- if (isTRUE(arr$temporary)) {
    lapply(seq_len(arr$dim), function(k) array_temp_elem_lang(arr, k))
  } else {
    lapply(arr$elems, var_lang, cx = cx)
  }
  args <- c(
    elems,
    if (length(dims) > 1L) list(.dim = cg_val(as.integer(dims))),
    if (!all(as.integer(lower) == 1L)) list(.lower = cg_val(as.integer(lower)))
  )
  arr_call <- rlang::call2("sas_array", !!!args)
  rlang::call2("[", arr_call, !!!lapply(e$index, gen_lang, cx = cx))
}

# The position of the element that array reference `e` names.
gen_array_idx <- function(e, cx) {
  arr <- cx$an$arrays[[e$name]]
  if (length(arr$dims) > 1L) {
    rlang::call2(
      "sas_rt_idx_md",
      cg_call("c", lapply(e$index, gen_lang, cx = cx)),
      cg_val(as.integer(arr$los)),
      cg_val(as.integer(arr$dims))
    )
  } else {
    rlang::call2("sas_rt_idx", gen_lang(e$index[[1]], cx), as.integer(arr$lo), as.integer(arr$dim))
  }
}

gen_array_ref <- function(e, cx) cg_text(gen_array_lang(e, cx))

# The values the variables read by a MERGE take at the start of a BY group:
# missing, also for a variable with a RETAIN initial value (that value is
# never seen); the initial PDV values when no variable has one.
merge_reset_lang <- function(vars, an) {
  has_init <- vapply(vars, function(v) !is.null(an$info[[v]]$init), NA)
  if (!any(has_init)) {
    return(rlang::call2("[", quote(pdv), cg_val(vars)))
  }
  cg_call(
    "list",
    stats::setNames(lapply(vars, function(v) proto_lang(an$info[[v]], use_init = FALSE)), vars)
  )
}

# A character constant of a variable of length `len`: the value padded to its
# length, or, when the padding is a long run of blanks, the call that pads it
# (`sas_as_char("", 200L)`), so that the code shows no run of blanks.
char_const_lang <- function(x, len) {
  v <- sas_as_char(x, len)
  if (!rlang::is_string(v)) {
    return(v)
  }
  t <- sub(" +$", "", v)
  if (nchar(v) - nchar(t) <= char_const_blanks) {
    return(v)
  }
  rlang::call2("sas_as_char", t, as.integer(len))
}
char_const_blanks <- 8L

proto_lang <- function(inf, use_init = TRUE) {
  init <- if (use_init) inf$init else NULL
  if (inf$type == "char") {
    return(char_const_lang(if (is.null(init)) "" else init, inf$len))
  }
  if (is.null(init)) {
    return(NA_real_)
  }
  code <- sas_miss_code(init)
  if (!is.na(code) && code != 1L) {
    return(rlang::call2("sas_na", paste0(".", miss_label(code))))
  }
  cg_num(init)
}

# The value of a PUT item: sas_rt_put_named(), sas_rt_put_fvalue() (an explicit
# format) or sas_rt_put_value().
put_item_lang <- function(it, cx) {
  # an array element: its value; named, the element variable's name
  if (!is.null(it$ref)) {
    if (identical(it$ref$node, "var")) {
      nm <- it$ref$name
      fmt <- it$fmt %||% cx$an$formats[[nm]]
      args <- c(list(var_lang(nm, cx)), if (!is.null(fmt)) list(fmt_lang(fmt)))
      if (it$kind == "named") {
        return(cg_call("sas_rt_put_named", c(list(cx$an$info[[nm]]$disp %||% nm), args)))
      }
      return(cg_call(if (!is.null(it$fmt)) "sas_rt_put_fvalue" else "sas_rt_put_value", args))
    }
    arr <- cx$an$arrays[[it$name]]
    v <- gen_array_lang(it$ref, cx)
    if (it$kind != "named") {
      return(cg_call("sas_rt_put_value", list(v)))
    }
    disps <- vapply(arr$elems, function(e) cx$an$info[[e]]$disp %||% e, "", USE.NAMES = FALSE)
    nm <- rlang::call2("[", cg_val(disps), v[[3]][[3]])
    return(cg_call("sas_rt_put_named", list(nm, v)))
  }
  fmt <- it$fmt %||% cx$an$formats[[it$name]]
  args <- c(list(var_lang(it$name, cx)), if (!is.null(fmt)) list(fmt_lang(fmt)))
  if (it$kind == "named") {
    return(cg_call("sas_rt_put_named", c(list(cx$an$info[[it$name]]$disp %||% it$name), args)))
  }
  cg_call(if (!is.null(it$fmt)) "sas_rt_put_fvalue" else "sas_rt_put_value", args)
}

put_line_lang <- function(s, cx, guard = NULL) {
  if (any(vapply(s$items, function(it) it$kind == "ptr", logical(1)))) {
    return(put_ptr_lang(s, cx, guard))
  }
  items <- lapply(s$items, function(it) if (it$kind == "lit") it$text else put_item_lang(it, cx))
  # literals and formatted (unnamed, explicit format) items add no trailing blank
  lit <- vapply(
    s$items,
    function(it) it$kind == "lit" || (it$kind == "value" && !is.null(it$fmt)),
    logical(1)
  )
  ln <- if (is.numeric(s$line) && length(s$line) == 1L) as.integer(s$line)
  file_args <- if (!is.null(cx$an$file)) list(.file = TRUE, .line = ln)
  cg_call(
    "sas_rt_put_line",
    c(items, if (any(lit)) list(.lit = cg_val(lit)), put_ls_arg(cx), file_args)
  )
}

# PUT with pointer controls: every item becomes a positioned piece of text.
# `guard`: in a vectorised step, the rows where the PUT executes (only these
# are laid out, so a pointer of a row that does not execute cannot stop it).
put_ptr_lang <- function(s, cx, guard = NULL) {
  piece <- function(...) cg_call("list", list(...))
  pieces <- lapply(s$items, function(it) {
    if (it$kind == "ptr") {
      return(if (it$k == "next") piece(k = "next") else piece(k = it$k, v = gen_lang(it$v, cx)))
    }
    if (it$kind == "lit") {
      return(piece(k = "text", s = it$text, blank = FALSE))
    }
    piece(k = "text", s = put_item_lang(it, cx), blank = it$kind == "named" || is.null(it$fmt))
  })
  ln <- if (is.numeric(s$line) && length(s$line) == 1L) as.integer(s$line)
  cg_call(
    "sas_rt_put_layout",
    c(
      list(cg_call("list", pieces)),
      put_ls_arg(cx),
      if (!is.null(cx$an$file)) list(.file = TRUE),
      list(.line = ln),
      if (!is.null(guard)) list(.guard = guard)
    )
  )
}

# The line size argument of the PUT helpers: a FILE passes its LRECL, the
# log's LINESIZE is read at run time.
put_ls_arg <- function(cx) {
  f <- cx$an$file
  if (is.null(f)) {
    return(NULL)
  }
  # FILE PRINT: no wrapping here; a line longer than LINESIZE fails loud
  # (sas_rt_print_file())
  list(.ls = if (identical(f$kind, "print")) 32767L else as.integer(f$lrecl))
}

# Input sources (shared by L1/L2 pipelines and the L3 loop) ---------------

# `where`: the analysed condition of the WHERE statement that applies (NULL
# when there is none).
ds_code <- function(d, an, obs_col = FALSE, where = NULL) {
  ds_opts_apply(ds_opts_record(d), an, obs_col = obs_col, where = where)
}

# A data set that SET or MERGE reads: its character variables take the
# length they have in the PDV (a LENGTH statement before the SET or MERGE
# statement), padded or truncated.
ds_read_code <- function(d, an, where = NULL) {
  x <- ds_code(d, an, where = where)
  m <- an$meta[[d$name]]
  fix <- list()
  types <- descriptor_lookup(m, "types", d$vars)
  lens <- descriptor_lookup(m, "lengths", d$vars)
  for (j in seq_along(d$vars)) {
    v <- d$vars[j]
    o <- d$out_names[j]
    if (!identical(types[[j]], "char")) {
      next
    }
    lp <- an$info[[o]]$len
    ld <- lens[[j]]
    if (!is.null(lp) && !is.na(lp) && !is.null(ld) && !identical(as.integer(lp), as.integer(ld))) {
      fix[[o]] <- rlang::call2("sas_as_char", rlang::sym(o), as.integer(lp))
    }
  }
  if (length(fix)) {
    x <- cgi_pipe(x, rlang::call2(quote(dplyr::mutate), !!!fix))
  }
  x
}

# One INPUT statement as a run-time spec for sas_rt_input_stmt().
input_spec_lang <- function(rd, an) {
  rcx <- new_cx("row", an)
  ptr <- function(v) {
    if (v$node %in% c("num", "str")) {
      return(if (v$node == "num") cg_num(v$value) else v$value)
    }
    cg_fn(alist(pdv = ), gen_lang(v, rcx))
  }
  items <- lapply(rd$items, function(it) {
    if (it$k != "var") {
      return(cg_call("list", c(list(k = it$k), if (!is.null(it$v)) list(v = ptr(it$v)))))
    }
    inf <- an$info[[it$name]]
    char <- identical(inf$type, "char")
    cg_call(
      "list",
      c(
        list(
          k = "var",
          name = it$name,
          disp = inf$disp %||% it$name,
          char = char,
          len = if (char) as.integer(inf$len) else NA_integer_,
          mode = it$mode
        ),
        if (!is.null(it$fmt)) list(fmt = fmt_lang(it$fmt)),
        if (it$mode == "column") list(from = as.integer(it$from), to = as.integer(it$to)),
        if (!is.null(it$cd)) list(cd = as.integer(it$cd)),
        if (isTRUE(it$amp)) list(amp = TRUE),
        if (isTRUE(it$tilde)) list(tilde = TRUE),
        if (nzchar(it$qq %||% "")) list(qq = it$qq)
      )
    )
  })
  rlang::call2("list", items = cg_call("list", items), hold = rd$hold %||% "")
}

# Its display in a source pipeline: one item per line.
input_spec_code <- function(rd, an) {
  x <- input_spec_lang(rd, an)
  x <- as.list(x)
  items <- vapply(as.list(x$items)[-1L], cg_text, "")
  sprintf(
    "list(items = list(\n    %s\n  ), hold = %s)",
    paste(items, collapse = ",\n    "),
    cg_text(x$hold)
  )
}

# Code that opens the input stream of a step (INFILE or DATALINES).
infile_open_lang <- function(an) {
  inf <- an$infile
  opts <- if (is.null(inf)) list() else inf$opts
  n_lines <- max(c(
    1L,
    vctrs::list_unchop(
      lapply(an$readers, function(r) {
        if (r$stmt != "input") {
          return(NULL)
        }
        vctrs::list_unchop(
          lapply(r$items, function(it) {
            if (it$k == "line" && it$v$node == "num") as.integer(it$v$value)
          }),
          ptype = integer(),
          name_spec = rlang::zap()
        )
      }),
      ptype = integer(),
      name_spec = rlang::zap()
    )
  ))
  ropts <- list(
    dlm = opts$dlm,
    dsd = opts$dsd,
    mode = opts$mode,
    firstobs = opts$firstobs,
    obs = opts$obs,
    ls = opts$ls,
    pad = opts$pad,
    lines = max(n_lines, opts$lines %||% 1L)
  )
  ropts <- Filter(Negate(is.null), ropts)
  if (!is.null(inf) && identical(inf$source$kind, "file")) {
    return(rlang::expr(sas_rt_infile_open(
      sas_rt_read_file(!!inf$source$path),
      opts = !!cg_val(ropts),
      instream = FALSE
    )))
  }
  dl <- an$dl
  if (is.null(dl)) {
    abort_unsupported("INFILE DATALINES without a DATALINES block", inf$line)
  }
  ropts$end_text <- if (isTRUE(dl$four)) ";;;;" else ";"
  rlang::call2(
    "sas_rt_infile_open",
    cg_datalines_val(dl$lines, dl$line_no),
    cg_line_range(as.integer(dl$line_no)),
    opts = cg_val(ropts)
  )
}

# The DATALINES records in the generated code: one string of the records
# joined by newlines when every record can stand in a raw string
# (cg_raw_ok()), else one string per record. The display writes the first
# argument of sas_rt_infile_open() as a raw string (cg_format()), and
# sas_rt_infile_open() splits it by its line numbers.
cg_datalines_val <- function(lines, line_no) {
  if (length(lines) >= 2L && length(line_no) == length(lines) && cg_raw_ok(lines)) {
    return(paste(lines, collapse = "\n"))
  }
  cg_val(lines)
}

# Line numbers: `first:last` when consecutive, else each one.
cg_line_range <- function(line_no) {
  n <- length(line_no)
  if (n == 0L) {
    return(quote(integer()))
  }
  if (n == 1L) {
    return(line_no)
  }
  if (n >= 2L && !anyNA(line_no) && all(diff(line_no) == 1L)) {
    return(call(":", as.numeric(line_no[1L]), as.numeric(line_no[n])))
  }
  rlang::call2("c", !!!as.list(line_no))
}

# The input source of a step: a [cgi()] item.
source_item <- function(an, rd = if (length(an$readers) > 0) an$readers[[1]] else NULL) {
  if (is.null(rd)) {
    return(cgi(quote(tibble::tibble(.rows = 1L))))
  }
  if (rd$stmt == "input") {
    end_var <- an$infile$opts$end
    inf <- infile_open_lang(an)
    spec <- input_spec_lang(rd, an)
    end <- if (!is.null(end_var)) list(end_var = end_var)
    return(cgi(
      cg_call("sas_rt_read_input", c(list(inf, spec), end)),
      sprintf(
        "sas_rt_read_input(%s, %s%s)",
        cg_text(inf),
        input_spec_code(rd, an),
        if (is.null(end)) "" else paste0(", end_var = ", cg_text(end_var))
      )
    ))
  }
  srcs <- lapply(rd$datasets, ds_read_code, an = an, where = an$dsir$slots$where$effective)
  in_vars <- vapply(rd$datasets, function(d) d$options$in_var %||% NA_character_, "")
  if (rd$stmt == "merge") {
    # match-merge: the input table of the observation plan (FIRST./LAST. included)
    args <- list(
      cg_call("list", lapply(srcs, `[[`, "lang")),
      by = cg_val(rd$by_spec$vars),
      descending = cg_val(rd$by_spec$descending),
      in_vars = cg_val(in_vars)
    )
    asg <- merge_assigned_vars(an)
    if (length(asg)) {
      args$assigned <- cg_val(asg)
      args$.line <- as.integer(rd$line)
    }
    return(cgi(
      cg_call("sas_rt_merge_input", args),
      sprintf(
        "sas_rt_merge_input(\n  list(\n    %s\n  ),\n  %s\n)",
        paste(vapply(srcs, `[[`, "", "text"), collapse = ",\n    "),
        paste0(names(args)[-1], " = ", vapply(args[-1], cg_text, ""), collapse = ", ")
      )
    ))
  }
  if (length(srcs) == 1 && all(is.na(in_vars))) {
    return(srcs[[1]])
  }
  by <- if (!is.null(rd$by_spec) && length(srcs) > 1) {
    list(by = cg_val(rd$by_spec$vars), descending = cg_val(rd$by_spec$descending))
  }
  args <- c(list(cg_call("list", lapply(srcs, `[[`, "lang")), in_vars = cg_val(in_vars)), by)
  cgi(
    cg_call("sas_rt_set_input", args),
    sprintf(
      "sas_rt_set_input(list(%s), %s)",
      paste(vapply(srcs, `[[`, "", "text"), collapse = ", "),
      paste0(names(args)[-1], " = ", vapply(args[-1], cg_text, ""), collapse = ", ")
    )
  )
}

input_columns <- function(an) {
  rd <- if (length(an$readers) > 0) an$readers[[1]] else NULL
  if (is.null(rd)) {
    return(character())
  }
  if (rd$stmt == "input") {
    return(unique(vctrs::list_unchop(
      lapply(an$readers, function(r) if (r$stmt == "input") input_var_names(r)),
      ptype = character(),
      name_spec = rlang::zap()
    )))
  }
  c(
    vctrs::list_unchop(
      lapply(rd$datasets, `[[`, "out_names"),
      ptype = character(),
      name_spec = rlang::zap()
    ),
    vctrs::list_unchop(
      lapply(rd$datasets, function(d) d$options$in_var),
      ptype = character(),
      name_spec = rlang::zap()
    )
  )
}

# Stages common to L1/L2/L3 input preparation: WHERE, _N_, END=, FIRST./LAST.
add_input_stages <- function(
  cx,
  include_n = TRUE,
  rd = if (length(cx$an$readers) > 0) cx$an$readers[[1]] else NULL
) {
  an <- cx$an
  if (include_n && "_n_" %in% an$order) {
    add_stage(cx, "mutate", list(`_n_` = quote(as.numeric(dplyr::row_number()))))
  }
  if (!is.null(rd) && !is.null(rd$end) && rd$stmt %in% c("set", "merge")) {
    add_stage(
      cx,
      "mutate",
      stats::setNames(list(quote(as.numeric(dplyr::row_number() == dplyr::n()))), rd$end)
    )
  }
  by <- rd$by_spec
  if (!is.null(by) && !is.null(rd) && rd$stmt == "set") {
    add_stage(cx, "mutate", by_flag_calls(by$vars))
  }
}

# The FIRST. and LAST. columns of the BY variables `by` (in BY order), as a
# named list of calls: `first.b = sas_first(<the BY variables up to b>)`
# and `last.b = sas_last(...)`.  From the `by_flag_full`-th BY variable on,
# a flag is that of the variable before combined with the change of its own
# variable (`pmax(first.a, sas_first(b))`: a group starts where any of the
# keys up to b changes, the same 0/1 values), so the calls of n BY variables
# hold n names, not n^2 (time n^2 in every pass that reads them).
by_flag_calls <- function(by) {
  n <- length(by)
  if (!n) {
    return(list())
  }
  keys <- lapply(by, as.name)
  flags <- vector("list", 2L * n)
  for (k in seq_len(n)) {
    if (k < by_flag_full) {
      args <- keys[seq_len(k)]
      flags[[2L * k - 1L]] <- as.call(c(quote(sas_first), args))
      flags[[2L * k]] <- as.call(c(quote(sas_last), args))
    } else {
      flags[[2L * k - 1L]] <- call(
        "pmax",
        as.name(paste0("first.", by[k - 1L])),
        call("sas_first", keys[[k]])
      )
      flags[[2L * k]] <- call(
        "pmax",
        as.name(paste0("last.", by[k - 1L])),
        call("sas_last", keys[[k]])
      )
    }
  }
  names(flags) <- paste0(c("first.", "last."), rep(by, each = 2L))
  flags
}
by_flag_full <- 9L

# Is `e` a FIRST./LAST. call of by_flag_calls()?
is_by_flag_call <- function(e) {
  if (!is.call(e)) {
    return(FALSE)
  }
  if (identical(e[[1]], quote(pmax)) && length(e) == 3L) {
    e <- e[[3]]
    if (!is.call(e)) {
      return(FALSE)
    }
  }
  identical(e[[1]], quote(sas_first)) || identical(e[[1]], quote(sas_last))
}

# A stage of the vectorised pipeline, as language objects: `mutate` a named
# list of column values, `filter` a condition, `raw` a call without its first
# argument.
add_stage <- function(cx, kind, code) {
  # (generating `code` may add a stage of its own first: all_rows_col())
  force(code)
  env_append(cx, "stages", list(kind = kind, code = code))
}

# A mutate value on one line; a multi-line one (case_when) continues at the
# indentation of its column.
mutate_value_text <- function(x) {
  if (is.call(x) && identical(x[[1]], quote(dplyr::case_when))) {
    parts <- vapply(
      seq_along(as.list(x))[-1L],
      function(i) {
        nm <- names(as.list(x))[i]
        paste0(if (!is.null(nm) && nzchar(nm)) paste0(nm, " = ") else "", cg_text(x[[i]]))
      },
      ""
    )
    return(paste0("dplyr::case_when(\n      ", paste(parts, collapse = ",\n      "), "\n    )"))
  }
  cg_text(x)
}

# `target <- src |> stages`: a [cgi()] item; `src` is one too. A mutate stage
# shows one column per line.
render_pipeline <- function(target, src, stages) {
  # runs of consecutive mutate stages become one mutate (their columns
  # combined once per run, not appended stage by stage)
  is_mut <- vapply(stages, function(s) identical(s$kind, "mutate"), NA)
  run_id <- cumsum(!is_mut | c(TRUE, !is_mut[-length(is_mut)]))
  merged <- lapply(split(seq_along(stages), run_id), function(ks) {
    s <- stages[[ks[1L]]]
    if (length(ks) > 1L) {
      s$code <- do.call(c, unname(lapply(stages[ks], `[[`, "code")))
    }
    s
  })
  x <- src
  for (s in merged) {
    for (st in stage_calls(s)) {
      x <- cgi_pipe(x, st)
    }
  }
  cgi_assign(target, x)
}

# The calls of a pipeline stage.  A mutate of more than `cg_mutate_max`
# columns becomes consecutive mutate() calls of at most that many (the same
# columns in the same order: each sees the columns of the calls before it):
# dplyr::mutate() copies its list of new columns per column, so one call of
# n columns took time n^2 (4000 assignments in one step).  A select of more
# columns names them in one character vector (select_lang()).
stage_calls <- function(s) {
  switch(
    s$kind,
    mutate = {
      code <- s$code
      n <- length(code)
      if (n <= cg_mutate_max) {
        list(rlang::call2(quote(dplyr::mutate), !!!code))
      } else {
        lapply(
          split(seq_len(n), ceiling(seq_len(n) / cg_mutate_max)),
          function(ks) rlang::call2(quote(dplyr::mutate), !!!code[ks])
        )
      }
    },
    filter = list(rlang::call2(quote(dplyr::filter), s$code)),
    raw = list(s$code)
  )
}
cg_mutate_max <- 500L

# L1 / L2: vectorised pipeline -------------------------------------------

new_guard <- function(cx) {
  cx$n_guard <- cx$n_guard + 1L
  paste0(".g", cx$n_guard)
}

and_guard <- function(guard, cond) {
  if (is.null(guard)) cond else rlang::call2("&", rlang::sym(guard), cond)
}

gen_vec_step <- function(an) {
  cx <- new_cx("vec", an)
  cx$out_args <- vec_out_args(an)
  cx$out_seen <- new.env(parent = emptyenv())
  cx$out_seen$names <- character()
  add_input_stages(cx)
  # the stages of the reading (the declared-input form leaves them to its shell)
  for (k in seq_along(cx$stages)) {
    cx$stages[[k]]$input <- TRUE
  }
  # the tables of the hash look-ups, loaded where the first row would run
  # their DECLARE (hash_lookup_form())
  for (t in an$hlookups) {
    if (!isTRUE(t$at_decl)) {
      add_stage(cx, "raw", rlang::call2("sas_rt_hash_ready", hl_sym(t$obj)))
    }
  }
  # a DECLARE after the read loads where it stands, on the first iteration
  # only (the iteration number `.hl_n`)
  if (any(vapply(an$hlookups, function(t) isTRUE(t$at_decl), NA))) {
    add_stage(cx, "mutate", list(.hl_n = quote(dplyr::row_number())))
  }
  snap <- isTRUE(an$output_pattern$snap)
  # PUT statements before other statements keep their lines where they stand
  # (sas_rt_put_keep()): the log is ordered by row, then statement
  cx$put_at <- put_not_last(an$stmts)
  n_output <- sum(vapply(an$stmts, function(s) identical(s$stmt, "output"), NA))
  if ((snap && n_output > 1L) || cx$put_at) {
    # OUTPUT statements write the output columns where they stand: the
    # row number orders the written rows (row, then statement order); PUT
    # statements use the same row number for their log lines
    add_stage(cx, "mutate", list(.r = quote(dplyr::row_number())))
  }
  # Variables created by the step start missing (or at their RETAIN value).
  inputs <- input_columns(an)
  # looked up once for all variables (hashed matches, not a scan per variable)
  infs <- list_lookup(an$info, an$order)
  init_at <- which(
    vapply(infs, function(inf) inf$kind == "data", NA) &
      !an$order %in% inputs &
      !an$order %in% names(an$sum_plan)
  )
  init_vars <- an$order[init_at]
  k0 <- NA_integer_
  if (length(init_vars) > 0) {
    add_stage(
      cx,
      "mutate",
      stats::setNames(lapply(infs[init_at], proto_lang), init_vars)
    )
    k0 <- length(cx$stages)
  }
  gen_vec_run(an$stmts, NULL, cx, top = TRUE)
  if (!is.na(k0)) {
    cx$stages <- drop_dead_inits(cx$stages, k0)
  }
  cx$stages <- apply_codegen_passes(cx$stages, list(an = an, reads_after = vec_reads_after(cx)))

  c(
    if (cx$put_at) list(cgi_assign(rlang::sym(".puts"), cgi(quote(sas_rt_put_new())))),
    lapply(an$hlookups, hl_table_item, an = an),
    list(render_pipeline(".df", source_item(an), cx$stages)),
    vec_put_item(cx),
    if (cx$put_at) list(put_flush_item(cx)),
    vec_output_item(an)
  ) |>
    structure(cx = cx)
}

# The output arguments of sas_data_output() for the program path's steps:
# each output data set keeps its variables in PDV order and renames the ones
# with another output name.
vec_out_args <- function(an) {
  outs <- an$dsir$slots$outputs
  out <- lapply(outs, function(o) {
    ren <- o$vars != o$out_names
    list(
      keep = o$vars,
      rename = if (any(ren)) stats::setNames(o$vars[ren], o$out_names[ren])
    )
  })
  names(out) <- sub("^work[.]", "", tolower(vapply(outs, `[[`, "", "name")))
  out
}

# Hash look-ups (hash_lookup_form()) ---------------------------------------

hl_sym <- function(obj) rlang::sym(paste0(".h_", obj))

# `.h_<obj> <- sas_rt_hash_table(...)`: the table of a look-up, before the
# pipeline (sas_rt_hash_ready() loads it).
hl_table_item <- function(t, an) {
  vars <- unique(c(t$keys, t$data))
  infs <- an$info[vars]
  types <- vapply(infs, `[[`, "", "type")
  ch <- vars[types == "char"]
  m <- an$meta[[t$dataset]]
  d <- t$ds_read
  # the lengths of the character variables as the data set is read (by their
  # names after RENAME= when DATASET: has data set options)
  ds_vars <- if (is.null(d)) m@names else d$vars
  ds_names <- if (is.null(d)) m@names else d$out_names
  ds_types <- descriptor_lookup(m, "types", ds_vars)
  is_ch <- vapply(ds_types, identical, NA, "char")
  ds_len <- stats::setNames(
    lapply(descriptor_lookup(m, "lengths", ds_vars[is_ch]), as.integer),
    ds_names[is_ch]
  )
  ds_ch <- intersect(ch, names(ds_len))
  args <- list(
    quote(work),
    t$dataset,
    keys = cg_val(t$keys),
    data = cg_val(t$data),
    types = cg_call("c", as.list(stats::setNames(types, vars))),
    lens = cg_call("c", stats::setNames(lapply(infs[ch], function(i) as.integer(i$len)), ch)),
    ds_lens = cg_call("c", ds_len[ds_ch]),
    always = isTRUE(t$always),
    .line = as.integer(t$line)
  )
  if (!is.null(d)) {
    args$load <- cg_fn(list(), ds_code(d, list(arrays = list()))$lang)
  }
  if (isTRUE(t$multi)) {
    args$multi <- TRUE
  }
  cgi_assign(hl_sym(t$obj), cgi(rlang::call2("sas_rt_hash_table", !!!args)))
}

# The mutate items of one look-up: the table row of each key (`.hl_<obj>`),
# the return code, the data variables.
hlookup_items <- function(s, cx) {
  h <- hl_sym(s$obj)
  at <- rlang::sym(paste0(".hl_", s$obj))
  keys <- cg_call("list", rlang::syms(s$keys))
  items <- list(rlang::call2("sas_rt_hash_lookup", h, keys))
  names(items) <- as.character(at)
  if (!is.null(s$rc)) {
    items[[s$rc]] <- rlang::call2("sas_rt_hash_found_rc", at)
  }
  for (v in s$data) {
    items[[v]] <- if (isTRUE(s$missing)) {
      rlang::call2("sas_rt_hash_value", h, v, at)
    } else {
      rlang::call2("sas_rt_hash_value", h, v, at, rlang::sym(v))
    }
  }
  c(items, stats::setNames(list(NULL), as.character(at)))
}

# The look-up table of hash object `obj` (hash_lookup_form()), or NULL.
hl_table_of <- function(an, obj) {
  for (t in an$hlookups) {
    if (identical(t$obj, obj)) {
      return(t)
    }
  }
  NULL
}

# The stages of a look-up statement: the table load where a DECLARE after the
# read stood, the walk over the items of a key, or a FIND / CHECK.
gen_vec_hlookup <- function(s, cx) {
  switch(
    s$method,
    load = add_stage(
      cx,
      "raw",
      rlang::call2("sas_rt_hash_ready", hl_sym(s$obj), first = ".hl_n")
    ),
    walk = add_stage(
      cx,
      "raw",
      rlang::call2(
        "sas_rt_hash_walk",
        hl_sym(s$obj),
        keys = cg_val(s$keys),
        rc = s$rc,
        cols = cg_val(unique(c(s$reads, s$assigned))),
        assigned = cg_val(s$assigned),
        body = walk_body_fn(s, cx)
      )
    ),
    add_stage(cx, "mutate", hlookup_items(s, cx))
  )
}

# The statements of a walk as `function(.df) .df |> <stages>`: vectorised
# over the rows that have an item of the same rank (sas_rt_hash_walk()).
walk_body_fn <- function(s, cx) {
  sub <- new_cx("vec", cx$an)
  sub$n_guard <- cx$n_guard
  sub$sum_inline <- TRUE
  gen_vec_run(s$body, NULL, sub)
  cx$n_guard <- sub$n_guard
  for (x in sub$stmt_code) {
    env_append(cx, "stmt_code", x)
  }
  pipe <- render_pipeline(".df", cgi(quote(.df)), sub$stages)$lang[[3L]]
  cg_fn(alist(.df = ), pipe)
}

# The names that the code after the pipeline of a vectorised step reads from
# `.df`: the PUT lines and their guards, the output condition, the output
# columns (see vec_put_item() and vec_output_item()).
vec_reads_after <- function(cx) {
  an <- cx$an
  puts <- unlist(lapply(cx$puts, function(p) c(pass_used_names(p$line), pass_used_names(p$guard))))
  outs <- unlist(lapply(an$dsir$slots$outputs, `[[`, "vars"))
  unique(c(puts, an$output_pattern$cond, outs))
}

# Drop the initial (missing) value of a variable that the mutate stages right
# after the initial values (stage `k0`) replace before anything reads it:
# `x = NA_real_, ..., x = 1` -> `x = 1`.  mutate() replaces the whole column,
# so the result is the same; the output select() sets the column order.  A
# value that names a column by a string or a selection helper reads every
# pending column (they keep their initial value).
drop_dead_inits <- function(stages, k0) {
  all_cols <- c(
    "pick",
    "across",
    "c_across",
    "cur_data",
    "cur_data_all",
    "everything",
    "all_of",
    "any_of",
    ".data",
    "starts_with",
    "ends_with",
    "matches",
    "contains",
    "num_range",
    "where",
    "get",
    "mget"
  )
  # the strings in a value (the names a value may give as strings), one
  # pass in C++ (src/tree_walk.cpp)
  strings <- lang_strings_cpp
  # the columns still pending: a flag per (unique) name, found through a
  # hashed environment, so each column of the later stages costs its own
  # names, not a pass over (or a hash of) all pending ones
  pend <- unique(names(stages[[k0]]$code))
  is_pend <- rep(TRUE, length(pend))
  named <- !is.na(pend) & nzchar(pend)
  ix <- list2env(as.list(stats::setNames(seq_along(pend), pend))[named], parent = emptyenv())
  at_blank <- match("", pend)
  pos <- function(x) {
    out <- rep(NA_integer_, length(x))
    ok <- !is.na(x) & nzchar(x)
    if (any(ok)) {
      out[ok] <- unlist(mget(x[ok], envir = ix, ifnotfound = list(NA_integer_)), use.names = FALSE)
    }
    out[!is.na(x) & !nzchar(x)] <- at_blank
    out
  }
  n_pend <- length(pend)
  dead <- vector(
    "list",
    sum(vapply(stages[seq_len(length(stages))], function(s) length(s$code), 0L))
  )
  nd <- 0L
  k <- k0 + 1L
  while (k <= length(stages) && stages[[k]]$kind == "mutate" && n_pend) {
    code <- stages[[k]]$code
    for (j in seq_along(code)) {
      e <- code[[j]]
      used <- c(all.names(e), strings(e))
      if (any(cond_helper_names %in% used) && cond_keeps(e)) {
        used <- c(used, cond_arg_names(e))
      }
      if (any(all_cols %in% used)) {
        is_pend[] <- FALSE
        n_pend <- 0L
        break
      }
      v <- names(code)[j]
      at <- pos(v)
      # a missing index (a code entry without a name) counts as not pending
      if (isTRUE(!is.na(at) && is_pend[at] && !v %in% used)) {
        nd <- nd + 1L
        dead[[nd]] <- v
      }
      hit <- pos(c(used, v))
      hit <- hit[!is.na(hit)]
      n_pend <- n_pend - sum(is_pend[unique(hit)])
      is_pend[hit] <- FALSE
    }
    k <- k + 1L
  }
  dead <- as.character(unlist(dead[seq_len(nd)]))
  if (!length(dead)) {
    return(stages)
  }
  keep <- !names(stages[[k0]]$code) %in% dead
  if (!any(keep)) {
    return(stages[-k0])
  }
  stages[[k0]]$code <- stages[[k0]]$code[keep]
  stages
}

# The PUT statements of a vectorised step: one line per iteration of the step
# (a row of `.df`), also for a PUT whose items are literals only (its line is
# computed once).
vec_put_lang <- function(cx) {
  if (length(cx$puts) == 0) {
    return(NULL)
  }
  sink <- rlang::sym(cx$sink)
  lines <- cg_call("list", lapply(cx$puts, `[[`, "line"))
  guards <- cg_call(
    "list",
    lapply(cx$puts, function(p) {
      if (is.null(p$guard)) TRUE else rlang::call2("$", rlang::sym(".df"), rlang::sym(p$guard))
    })
  )
  assign_lang(
    sink,
    rlang::call2("c", sink, cg_call("sas_rt_put_rows", list(lines, guards, n = quote(nrow(.df)))))
  )
}

# `.log <- c(.log, sas_rt_put_flush(.puts))`: the lines kept by the PUT
# statements of a vectorised step, in row then statement order.
put_flush_item <- function(cx) {
  sink <- rlang::sym(cx$sink)
  cgi(assign_lang(sink, rlang::call2("c", sink, quote(sas_rt_put_flush(.puts)))))
}

# Is a PUT statement followed, in program order, by a statement that is not a
# declaration or another PUT?  Then each PUT keeps its line where it stands
# (the values at that point, also of rows a later DELETE or subsetting IF
# drops).
put_not_last <- function(stmts) {
  seen <- FALSE
  stmt_any(stmts, function(s) {
    if (identical(s$stmt, "put")) {
      seen <<- TRUE
      return(FALSE)
    }
    seen && !is_inert(s)
  })
}

# Its display: one argument of sas_rt_put_rows() per line, one PUT per line.
vec_put_item <- function(cx) {
  x <- vec_put_lang(cx)
  if (is.null(x)) {
    return(list())
  }
  rows <- x[[3]][[3]]
  args <- function(l, sep) paste(vapply(as.list(l)[-1L], cg_text, ""), collapse = sep)
  list(cgi(
    x,
    sprintf(
      "%s <- c(%s, sas_rt_put_rows(\n  list(%s),\n  list(%s),\n  n = nrow(.df)\n))",
      cx$sink,
      cx$sink,
      args(rows[[2]], ",\n       "),
      args(rows[[3]], ", ")
    )
  ))
}

select_lang <- function(o) {
  if (length(o$vars) > cg_mutate_max) {
    # one character vector: tidyselect joins the selection argument by
    # argument (time n^2 in the number of columns)
    cols <- o$vars
    if (any(o$vars != o$out_names)) {
      names(cols) <- ifelse(o$vars == o$out_names, "", o$out_names)
    }
    return(cg_call(
      "dplyr::select",
      list(cg_call("dplyr::all_of", list(rlang::call2("c", !!!cols))))
    ))
  }
  cols <- rlang::syms(o$vars)
  if (any(o$vars != o$out_names)) {
    names(cols) <- ifelse(o$vars == o$out_names, "", o$out_names)
  }
  cg_call("dplyr::select", cols)
}
select_code <- function(o) cg_text(select_lang(o))

# One item per output data set, in DATA statement order: the rows of the
# OUTPUT statements that write to it (sas_data_output()), or every row
# (implicit OUTPUT, or the condition of a single OUTPUT at the end).
vec_output_item <- function(an) {
  if (isTRUE(an$output_pattern$snap)) {
    return(list())
  }
  outs <- an$dsir$slots$outputs
  lapply(seq_along(outs), function(k) vec_output_one(an, outs[[k]], k))
}

vec_output_one <- function(an, o, k) {
  x <- cgi(rlang::sym(".df"))
  if (!is.null(an$output_pattern$cond)) {
    x <- cgi_pipe(
      x,
      rlang::call2(
        quote(dplyr::filter),
        rlang::call2("sas_true", rlang::sym(an$output_pattern$cond))
      ),
      sep = " |>\n  "
    )
  }
  x <- cgi_pipe(x, select_lang(o), sep = " |>\n  ")
  work_assign(o$name, x)
}

# `work$name <- x`
work_assign <- function(name, x) {
  target <- rlang::call2("$", rlang::sym("work"), rlang::sym(name))
  cgi_assign(target, x)
}

# The vectorised statements run on ast_fold()'s explicit stack (deeply nested
# blocks).  A task generates a statement ("stmt"), runs the generation steps
# between the blocks of a compound statement ("act") or gives its task only
# when it is reached ("defer": a guard made by an earlier step).
gen_vec_run <- function(stmts, guard, cx, top = FALSE) {
  old <- cx$inexact
  on.exit(cx$inexact <- old)
  ast_fold(gen_vec_block(stmts, guard, cx, top), gen_vec_task)
  invisible()
}

gen_vec_task <- function(x) {
  if (inherits(x, "sasonr_ast_open")) {
    return(x)
  }
  switch(
    x$t,
    stmt = {
      n0 <- length(x$cx$stages)
      r <- gen_vec_stmt(x$s, x$guard, x$cx)
      n1 <- length(x$cx$stages)
      if (n1 > n0) {
        cx_note_stmt(x$cx, x$s, lapply(x$cx$stages[seq.int(n0 + 1L, n1)], `[[`, "code"))
      }
      r
    },
    act = {
      x$f()
      NULL
    },
    defer = {
      y <- x$f()
      if (!is.null(y)) gen_vec_task(y)
    }
  )
}

gv_stmt <- function(s, guard, cx) list(t = "stmt", s = s, guard = guard, cx = cx)
gv_act <- function(f) list(t = "act", f = f)
gv_defer <- function(f) list(t = "defer", f = f)

gen_vec_block <- function(stmts, guard, cx, top = FALSE) {
  kids <- lapply(seq_along(stmts), function(i) {
    if (top && i %in% cx$an$skip_top) {
      op <- cx$an$output_pattern
      # `if c then output;` at the end: the condition where it stands, the
      # output keeps the rows where it is true (vec_output_item())
      if (!is.null(op$expr) && identical(op$idx, i)) {
        return(gv_act(function() {
          add_stage(
            cx,
            "mutate",
            stats::setNames(
              list(rlang::call2("sas_true", gen_lang(sc_cond(op$expr), cx))),
              op$cond
            )
          )
        }))
      }
      return(NULL)
    }
    if (top) {
      return(gv_defer(function() {
        if (!gen_vec_carry(i, cx) && !gen_vec_recur(i, cx)) gv_stmt(stmts[[i]], guard, cx)
      }))
    }
    gv_stmt(stmts[[i]], guard, cx)
  })
  ast_open(Filter(Negate(is.null), kids), function(v) NULL)
}

# Carry-forward assignments (see carry_plan_for()): each assignment records its
# value and firing flag where it stands; the last one fills the column forward.
gen_vec_carry <- function(i, cx) {
  an <- cx$an
  hit <- FALSE
  for (v in names(an$carry_plan)) {
    plan <- an$carry_plan[[v]]
    k <- which(vapply(plan$sets, `[[`, 0L, "idx") == i)
    if (length(k) == 0) {
      next
    }
    hit <- TRUE
    set <- plan$sets[[k]]
    cv <- sprintf(".cv_%s_%d", v, seq_along(plan$sets))
    cs <- sprintf(".cs_%s_%d", v, seq_along(plan$sets))
    cond <- if (is.null(set$cond)) {
      TRUE
    } else {
      rlang::call2("sas_true", gen_lang(sc_cond(set$cond), cx))
    }
    cx$inexact <- !is.null(set$cond)
    val <- coerce_var_lang(gen_lang(set$value, cx), v, cx)
    cx$inexact <- FALSE
    add_stage(cx, "mutate", stats::setNames(list(val, cond), c(cv[k], cs[k])))
    if (i == plan$last) {
      carry <- rlang::call2(
        "sas_retain",
        cg_call("list", rlang::syms(cv)),
        .when = cg_call("list", rlang::syms(cs)),
        .init = proto_lang(an$info[[v]])
      )
      add_stage(cx, "mutate", stats::setNames(list(carry), v))
    }
  }
  hit
}

# A retained running value `t = t + e;` (see recur_plan_for()): the values of
# e in a column `.re_t`, then t over the rows (sas_rt_recur_add()), with the
# place of the + operator for the missing-value NOTE.
gen_vec_recur <- function(i, cx) {
  an <- cx$an
  for (v in names(an$recur_plan)) {
    plan <- an$recur_plan[[v]]
    if (!identical(plan$idx, i)) {
      next
    }
    s <- an$stmts[[i]]
    full <- gen_lang(s$value, cx)
    head <- if (is.call(full)) full[[1]]
    if (!identical(head, quote(sas_add))) {
      rlang::abort("gen_vec_recur(): unexpected form of `t + e`.", .internal = TRUE)
    }
    extra <- as.list(full)[-1]
    extra <- extra[startsWith(names(extra) %||% rep("", length(extra)), ".")]
    e <- if (plan$side == "lhs") s$value$rhs else s$value$lhs
    re <- paste0(".re_", v)
    reset <- !is.null(plan$reset_var)
    args <- c(
      list(
        rlang::sym(re),
        cg_num(as.numeric(if (reset) plan$reset_value else plan$init))
      ),
      if (reset) {
        list(first = rlang::sym(plan$reset_var))
      } else {
        list(n = quote(dplyr::n()))
      },
      list(side = plan$side),
      extra
    )
    add_stage(cx, "mutate", stats::setNames(list(gen_lang(e, cx)), re))
    add_stage(cx, "mutate", stats::setNames(list(cg_call("sas_rt_recur_add", args)), v))
    return(TRUE)
  }
  FALSE
}

# `v = val` (or, under `guard`, `v = sas_if_else(guard ~ val, .else = v)`)
# as a one-item mutate list.  `guard`: the name of a guard column or a
# condition.  A value that cannot be subset (mask_rows_lang()) is computed
# over every row first, as a column of its own (all_rows_col()).
assign_item <- function(v, val, guard, cx) {
  if (is.null(guard)) {
    return(stats::setNames(list(val), v))
  }
  if (is.character(guard)) {
    guard <- rlang::sym(guard)
  }
  f <- mask_rows_lang(val, cx) %||% all_rows_col(val, cx)
  stats::setNames(list(case_call(list(guard), list(f), rlang::sym(v))), v)
}

# The generated code `x` as a column of its own (`.kN`) computed over every
# row before the statement that uses it, for a value or condition that cannot
# be subset (mask_rows_lang()): its name.
all_rows_col <- function(x, cx) {
  cx$n_tmp <- cx$n_tmp + 1L
  tmp <- paste0(".k", cx$n_tmp)
  add_stage(cx, "mutate", stats::setNames(list(x), tmp))
  rlang::sym(tmp)
}

# `v = <value>` under `guard` (a guard column name, a condition or NULL) with
# the value computed only on the rows where the statement runs (sas_if_else()):
# its NOTEs, data errors and missing-value places are those of the row loop.
# `gen` generates the value (called with exact counts first).  A value that
# cannot be subset (mask_rows_lang()) is computed over every row first
# (all_rows_col()); one with effects then has inexact counts (any count
# re-runs the step row by row).
guarded_assign_item <- function(v, guard, cx, gen) {
  if (is.null(guard)) {
    return(assign_item(v, gen(), NULL, cx))
  }
  old <- cx$inexact
  cx$inexact <- FALSE
  snap <- ct_snapshot()
  val <- gen()
  cx$inexact <- old
  if (is.null(mask_rows_lang(val, cx)) && !if_effect_free(val)) {
    ct_restore(snap)
    val <- gen()
  }
  assign_item(v, val, guard, cx)
}

# The value of a statement under `guard` computed only on the rows where it
# runs (missing elsewhere), as guarded_assign_item() does; the sum statement
# ignores the other rows.
guarded_value <- function(guard, cx, gen) {
  if (is.null(guard)) {
    return(gen())
  }
  old <- cx$inexact
  cx$inexact <- FALSE
  snap <- ct_snapshot()
  val <- gen()
  cx$inexact <- old
  f <- if (if_effect_free(val)) NULL else mask_rows_lang(val, cx)
  if (is.null(f)) {
    if (if_effect_free(val)) {
      return(val)
    }
    ct_restore(snap)
    return(gen())
  }
  case_call(list(rlang::sym(guard)), list(f), NA_real_)
}

# The public call for a sum plan the five arguments express: the cumulative
# sum of the sum statement with its run starts and execution mask. A reset
# to a value other than init cannot be written with .by; NULL keeps the
# internal form for that shape.
sum_stmt_public_call <- function(v, plan, e, guard, at = NULL) {
  if (!is.null(plan$reset_stmt)) {
    if (!identical(as.numeric(plan$reset_value), as.numeric(plan$init))) {
      return(NULL)
    }
    init <- plan$init
    by <- paste0(".rsm_", v)
  } else if (!is.null(plan$reset_var)) {
    init <- plan$reset_value
    by <- plan$reset_var
  } else {
    init <- plan$init
    by <- NULL
  }
  # dplyr recycles a constant expression; the public call needs x at the
  # length of the rows.
  if (!length(all.vars(e))) {
    e <- rlang::call2("rep_len", e, quote(dplyr::n()))
  }
  args <- list(e, init = cg_num(as.numeric(init)))
  if (!is.null(by)) {
    args$.by <- rlang::sym(by)
  }
  if (!is.null(guard)) {
    args$.when <- rlang::sym(guard)
  }
  if (!is.null(at)) {
    args$.at <- at$.at
  }
  rlang::call2("sas_cumsum", !!!args)
}

# A vectorised sum statement `v + e;` (see the plans of classify_step()): the
# public sas_cumsum() call where the plan fits, else the internal form: an
# increment column `.inc_v` and the running total as the (grouped)
# cumulative sum of collapse, which adds in row order in double precision
# as the sum statement does (R's cumsum() accumulates in extended precision).
# The total starts at the RETAIN value, or at the reset value on every row
# of the FIRST. flag of `if first.g then v = c;`. Under a `guard` (the sum
# statement inside IF/SELECT) a row where it does not run adds nothing
# (`run =`: a missing total stays missing there). `mv_at`: the place of a
# SUM(v, e) call the statement replaces (a DOW loop, dow_flatten()), whose
# missing results the log counts; that shape stays on the internal form.
sum_stmt_internal_items <- function(v, plan, e, guard, mv_at = NULL) {
  # a reset under conditions (`if c then v = 0;`): the rows where it runs, in
  # the column `.rsm_v` its statement made (gen_vec_stmt()); the first row
  # starts at the RETAIN value unless the reset runs there
  rows <- if (!is.null(plan$reset_stmt)) paste0(".rsm_", v) else plan$reset_var
  reset <- !is.null(rows)
  start <- as.numeric(if (reset) plan$reset_value else plan$init)
  inc <- paste0(".inc_", v)
  inc_args <- list(e, cg_num(start))
  if (reset) {
    inc_args$first <- rlang::sym(rows)
  } else {
    inc_args$n <- quote(dplyr::n())
  }
  if (!is.null(guard)) {
    inc_args$run <- rlang::sym(guard)
  }
  if (!is.null(plan$reset_stmt)) {
    inc_args$init <- cg_num(as.numeric(plan$init))
  }
  fc_args <- list(rlang::sym(inc))
  if (reset) {
    fc_args$g <- rlang::call2("sas_rt_runs", rlang::sym(rows))
  }
  if (is.na(start)) {
    fc_args$na.rm <- TRUE
  }
  total <- rlang::call2("sas_rt_sum_total", cg_call("collapse::fcumsum", fc_args))
  if (!is.null(mv_at)) {
    total <- cg_call("sas_rt_mv_res", list(total, rlang::call2("c", !!!as.integer(mv_at))))
  }
  stats::setNames(list(cg_call("sas_rt_sum_incr", inc_args), total), c(inc, v))
}

sum_stmt_items <- function(v, plan, e, guard, mv_at = NULL, at = NULL) {
  public <- if (is.null(mv_at)) sum_stmt_public_call(v, plan, e, guard, at) else NULL
  if (!is.null(public)) {
    return(stats::setNames(list(public), v))
  }
  sum_stmt_internal_items(v, plan, e, guard, mv_at)
}

# The rows where a statement under `guard` runs, as a logical column value:
# TRUE without a guard.
reset_rows_lang <- function(guard) {
  if (is.null(guard)) {
    return(TRUE)
  }
  if (is.character(guard)) {
    guard <- rlang::sym(guard)
  }
  rlang::call2("%in%", guard, TRUE)
}

gen_vec_stmt <- function(s, guard, cx) {
  an <- cx$an
  old <- cx$inexact
  cx$inexact <- isTRUE(old) || !is.null(guard)
  # the rows where the expressions of `s` run (a LAG/DIF call there advances
  # its queue on those rows only)
  old_run <- cx$run_guard
  cx$run_guard <- guard
  on.exit({
    cx$inexact <- old
    cx$run_guard <- old_run
  })
  r <- switch(
    s$stmt,
    assign = {
      v <- s$target$name
      rs <- an$sum_plan[[v]]$reset_stmt
      if (!is.null(rs) && identical(s, rs)) {
        # the reset of a sum statement's total (see sum_stmt_items()): the
        # rows where it runs
        add_stage(cx, "mutate", stats::setNames(list(reset_rows_lang(guard)), paste0(".rsm_", v)))
        cx$resets <- c(cx$resets, v)
      } else {
        add_stage(
          cx,
          "mutate",
          guarded_assign_item(v, guard, cx, function() {
            coerce_var_lang(deep_arith_final(gen_lang(s$value, cx), cx, guard, s$line), v, cx)
          })
        )
      }
    },
    sum = if (isTRUE(cx$sum_inline)) {
      # in the statements of a hash walk: SUM(total, value) on the rows where
      # it runs (sas_rt_hash_walk() keeps the total of each row)
      v <- s$target$name
      add_stage(
        cx,
        "mutate",
        guarded_assign_item(v, guard, cx, function() {
          rlang::call2("sas_rt_sum_stmt", rlang::sym(v), gen_lang(s$value, cx))
        })
      )
    } else {
      v <- s$target$name
      plan <- an$sum_plan[[v]]
      if (!is.null(plan$reset_stmt) && !v %in% cx$resets) {
        rlang::abort(
          "gen_vec_stmt(): the reset of a sum statement was not generated.",
          .internal = TRUE
        )
      }
      add_stage(
        cx,
        "mutate",
        sum_stmt_items(
          v,
          plan,
          guarded_value(guard, cx, function() gen_lang(s$value, cx)),
          guard,
          mv_at = s$mv_at,
          at = if (!is.null(s$col)) cg_at(s$line, s$col)
        )
      )
    },
    substr_assign = {
      v <- s$var
      add_stage(
        cx,
        "mutate",
        guarded_assign_item(v, guard, cx, function() {
          cg_call(
            "sas_fn_substr<-",
            c(
              list(
                rlang::sym(v),
                gen_lang(s$pos, cx),
                if (!is.null(s$len)) gen_lang(s$len, cx),
                value = gen_lang(s$value, cx)
              ),
              cg_at(s$line, s$col)
            )
          )
        })
      )
    },
    "if" = gen_vec_if(s, guard, cx),
    call = if (s$routine %in% c("missing", "sortn", "sortc")) {
      gen_vec_call_vars(s, guard, cx)
    },
    subset_if = {
      cond <- rlang::call2("sas_true", gen_lang(sc_cond(s$cond), cx))
      if (is.null(guard)) {
        cond <- cg_plain_cond(cond, cx)
      }
      add_stage(
        cx,
        "filter",
        if (is.null(guard)) {
          cond
        } else {
          rlang::call2(
            "!",
            rlang::call2("(", rlang::call2("&", rlang::sym(guard), rlang::call2("!", cond)))
          )
        }
      )
    },
    delete = add_stage(
      cx,
      "filter",
      if (is.null(guard)) FALSE else rlang::call2("!", rlang::sym(guard))
    ),
    do = gen_vec_block(s$body, guard, cx),
    output = {
      names_out <- sub("^work[.]", "", tolower(vapply(an$dsir$slots$outputs, `[[`, "", "name")))
      to <- if (length(s$targets)) {
        names_out[match(s$targets, vapply(an$dsir$slots$outputs, `[[`, "", "name"))]
      } else {
        names_out
      }
      when <- if (!is.null(guard)) rlang::sym(guard) else NULL
      add_stage(
        cx,
        "raw",
        ds_form_output_call(to, names_out, cx$out_args, when, cx$out_seen)
      )
    },
    # STOP as a row cut (stop_cut_at(): only right after the reading)
    stop = add_stage(
      cx,
      "raw",
      cg_call("sas_rt_stop_cut", if (!is.null(guard)) list(guard))
    ),
    select = gen_vec_select(s, guard, cx),
    hlookup = gen_vec_hlookup(s, cx),
    put = if (isTRUE(cx$put_at)) {
      # the line of the rows where the PUT runs, kept with its row number
      cx$n_put <- (cx$n_put %||% 0L) + 1L
      col <- paste0(".put", cx$n_put)
      line <- put_line_lang(s, cx, if (!is.null(guard)) rlang::sym(guard))
      add_stage(cx, "mutate", stats::setNames(list(line), col))
      add_stage(
        cx,
        "raw",
        cg_call("sas_rt_put_keep", c(list(quote(.puts), col), if (!is.null(guard)) list(guard)))
      )
    } else {
      g <- if (is.null(guard)) {
        quote(rep(TRUE, nrow(.df)))
      } else {
        rlang::call2("$", rlang::sym(".df"), rlang::sym(guard))
      }
      cx$puts <- c(
        cx$puts,
        list(list(guard = guard, line = put_line_lang(s, with_mode(cx, "out"), g)))
      )
    },
    NULL
  )
  if (inherits(r, "sasonr_ast_open")) {
    # a block: the setting holds while its statements are generated
    on.exit()
    done <- r$done
    r$done <- function(v) {
      done(v)
      cx$inexact <- old
      cx$run_guard <- old_run
      NULL
    }
    return(r)
  }
  invisible()
}

# CALL MISSING / SORTN / SORTC on variables: a mutate stage of the
# sas_call_missing() / sas_call_sortn() / sas_call_sortc() tibble helpers
# (whole columns: set to missing, or sorted per row).  In an IF branch (guard)
# the rows where the branch does not run keep their values (assign_item()).
gen_vec_call_vars <- function(s, guard, cx) {
  nms <- vapply(s$targets, function(t) t$name, "")
  cols <- stats::setNames(lapply(nms, rlang::sym), nms)
  fn <- switch(
    s$routine,
    missing = "sas_call_missing",
    sortn = "sas_call_sortn",
    sortc = "sas_call_sortc"
  )
  if (is.null(guard)) {
    return(add_stage(cx, "mutate", list(rlang::call2(fn, !!!cols))))
  }
  # in an IF branch the helper sorts (sets missing) only the rows the branch
  # runs (`.rows = guard`); the other rows keep their values - one call for
  # all the targets
  g <- if (is.character(guard)) rlang::sym(guard) else guard
  add_stage(cx, "mutate", list(rlang::call2(fn, !!!cols, .rows = g)))
}

# Collect an IF / ELSE IF chain whose branches all assign one variable.
if_chain <- function(s) {
  # (a DO block of one statement is that statement)
  one <- function(b) {
    if (
      !is.null(b) &&
        identical(b$stmt, "do") &&
        identical(b$kind, "block") &&
        length(b$body) == 1L
    ) {
      return(b$body[[1L]])
    }
    b
  }
  conds <- list()
  vals <- list()
  cur <- s
  repeat {
    th <- one(cur$then)
    if (th$stmt != "assign" || th$target$node != "var") {
      return(NULL)
    }
    conds <- c(conds, list(cur$cond))
    vals <- c(vals, list(th))
    e <- one(cur[["else"]])
    if (is.null(e)) {
      break
    }
    if (e$stmt == "if") {
      cur <- e
      next
    }
    if (e$stmt == "assign" && e$target$node == "var") {
      return(list(conds = conds, vals = vals, default = e))
    }
    return(NULL)
  }
  list(conds = conds, vals = vals, default = NULL)
}

# `v = sas_if_else(...)` (`select`: sas_select()) of the generated arms
# `conds` ~ `vals` and `default` (NULL: none, the variable keeps its value)
# under `guard`, as a one-item mutate list.  A condition or value that cannot
# be subset (mask_rows_lang()) is computed over every row first
# (all_rows_col()); the others on the rows of their branch.  The arms are
# generated with inexact counts (any count re-runs the step row by row).
chain_all_item <- function(v, conds, vals, default, guard, cx, select = FALSE, at = NULL) {
  sub <- function(x) mask_rows_lang(x, cx) %||% all_rows_col(x, cx)
  cm <- Map(function(x, k) if (k == 1L && is.null(guard)) x else sub(x), conds, seq_along(conds))
  vm <- lapply(vals, sub)
  dm <- if (is.null(default)) rlang::sym(v) else sub(default)
  call <- case_call(cm, vm, dm, select, at = if (select) at else NULL)
  if (!is.null(guard)) {
    g <- if (is.character(guard)) rlang::sym(guard) else guard
    call <- case_call(list(g), list(call), rlang::sym(v))
  }
  stats::setNames(list(call), v)
}

gen_vec_if <- function(s, guard, cx) {
  an <- cx$an
  ch <- if_chain(s)
  targets <- unique(vapply(
    c(ch$vals, if (!is.null(ch$default)) list(ch$default)),
    function(a) a$target$name,
    ""
  ))
  # (a LAG/DIF call in the chain needs the guard of the rows where it runs;
  # the reset of a sum statement's total is generated by gen_vec_stmt())
  if (
    !is.null(ch) &&
      length(targets) == 1 &&
      !stmt_has_lag(s) &&
      is.null(an$sum_plan[[targets]]$reset_stmt) &&
      !any(vapply(
        c(ch$vals, if (!is.null(ch$default)) list(ch$default)),
        function(a) deep_arith_ast(a$value),
        NA
      ))
  ) {
    v <- targets
    item <- masked_chain_item(v, ch$conds, ch$vals, ch$default, guard, cx, function(a) {
      coerce_var_lang(deep_arith_final(gen_lang(a$value, cx), cx, guard, s$line), v, cx)
    })
    if (!is.null(item)) {
      add_stage(cx, "mutate", item)
      return(invisible())
    }
    old <- cx$inexact
    on.exit(cx$inexact <- old)
    conds <- lapply(seq_along(ch$conds), function(k) {
      if (k > 1) {
        cx$inexact <- TRUE
      }
      rlang::call2("sas_true", gen_lang(sc_cond(ch$conds[[k]]), cx))
    })
    cx$inexact <- TRUE
    vals <- lapply(ch$vals, function(a) {
      coerce_var_lang(deep_arith_final(gen_lang(a$value, cx), cx, guard, s$line), v, cx)
    })
    default <- if (is.null(ch$default)) {
      NULL
    } else {
      coerce_var_lang(deep_arith_final(gen_lang(ch$default$value, cx), cx, guard, s$line), v, cx)
    }
    add_stage(cx, "mutate", chain_all_item(v, conds, vals, default, guard, cx))
    return(invisible())
  }
  item <- block_frame_item(s, guard, cx)
  if (!is.null(item)) {
    add_stage(cx, "mutate", item)
    return(invisible())
  }
  g <- new_guard(cx)
  add_stage(cx, "mutate", stats::setNames(list(guard_cond_lang(s$cond, guard, cx)), g))
  kids <- list(gv_stmt(s$then, g, cx))
  if (!is.null(s[["else"]])) {
    b <- new.env(parent = emptyenv())
    kids <- c(
      kids,
      list(
        gv_act(function() {
          b$g2 <- new_guard(cx)
          add_stage(
            cx,
            "mutate",
            stats::setNames(list(and_guard(guard, rlang::call2("!", rlang::sym(g)))), b$g2)
          )
        }),
        gv_defer(function() gv_stmt(s[["else"]], b$g2, cx))
      )
    )
  }
  ast_open(kids, function(v) NULL)
}

# `if c then do; a = ...; b = ...; end; [else ...;]` whose branches are
# assignments only (a DO block or one assignment, each variable once per
# branch, at least one branch with two, or an ELSE IF chain over several
# variables) as one unnamed sas_if_else() item
# whose branches are data frames: `sas_if_else(c ~ tibble::tibble(a = ..., b
# = ...))`.  An ELSE IF chain of such branches is one call with a branch per
# condition: `sas_if_else(c1 ~ tibble::tibble(...), c2 ~ tibble::tibble(...),
# .else = ...)` (each condition evaluated on the rows no earlier one took, as
# the chain does).  The values run in order on the rows of their branch (a
# later value reads an earlier one of its block, as the statements of the
# block do), the variables a branch does not assign keep their values.  NULL
# when the shape does not fit or a value or a condition cannot be subset
# (mask_rows_lang()).
block_frame_item <- function(s, guard, cx) {
  an <- cx$an
  stmts_of <- function(b) {
    if (is.null(b)) {
      return(list())
    }
    if (b$stmt == "do" && identical(b$kind, "block")) {
      return(b$body)
    }
    list(b)
  }
  fits <- function(b) {
    if (!length(b)) {
      return(FALSE)
    }
    for (x in b) {
      if (
        !identical(x$stmt, "assign") ||
          !identical(x$target$node, "var") ||
          !is.null(an$sum_plan[[x$target$name]]$reset_stmt)
      ) {
        return(FALSE)
      }
    }
    !anyDuplicated(vapply(b, function(x) x$target$name, ""))
  }
  # the conditions and branches of the chain (a list, combined once)
  conds <- list()
  branches <- list()
  cur <- s
  repeat {
    b <- stmts_of(cur$then)
    if (!fits(b)) {
      return(NULL)
    }
    conds[[length(conds) + 1L]] <- cur$cond
    branches[[length(branches) + 1L]] <- b
    e <- cur[["else"]]
    if (is.null(e)) {
      other <- NULL
      break
    }
    if (identical(e$stmt, "if") && fits(stmts_of(e$then))) {
      cur <- e
      next
    }
    other <- stmts_of(e)
    if (!fits(other)) {
      return(NULL)
    }
    break
  }
  # (one assignment per branch: an ELSE IF chain over two variables or more;
  # a chain over one variable is masked_chain_item()'s)
  one <- max(lengths(branches), length(other)) < 2L
  if (one && length(conds) > 1L) {
    tv <- vapply(c(unlist(branches, recursive = FALSE), other), function(x) x$target$name, "")
    one <- length(unique(tv)) < 2L
  }
  if (one || stmt_has_lag(s)) {
    return(NULL)
  }
  old <- cx$inexact
  on.exit(cx$inexact <- old)
  cx$inexact <- FALSE
  snap <- ct_snapshot()
  res <- NULL
  on.exit(if (is.null(res)) ct_restore(snap), add = TRUE)
  vars <- character()
  frame_of <- function(b) {
    vals <- lapply(b, function(x) {
      mask_rows_lang(coerce_var_lang(gen_lang(x$value, cx), x$target$name, cx), cx)
    })
    if (any(vapply(vals, is.null, logical(1)))) {
      return(NULL)
    }
    names(vals) <- vapply(b, function(x) x$target$name, "")
    vars <<- union(vars, names(vals))
    cg_call("tibble::tibble", vals)
  }
  cl <- vector("list", length(conds))
  frames <- vector("list", length(conds))
  for (k in seq_along(conds)) {
    cl[[k]] <- rlang::call2("sas_true", gen_lang(sc_cond(conds[[k]]), cx))
    # (the first condition runs on every row unless a guard holds the step)
    if ((k > 1L || !is.null(guard)) && is.null(mask_rows_lang(cl[[k]], cx))) {
      return(NULL)
    }
    frames[[k]] <- frame_of(branches[[k]])
    if (is.null(frames[[k]])) {
      return(NULL)
    }
  }
  other_frame <- NULL
  if (length(other)) {
    other_frame <- frame_of(other)
    if (is.null(other_frame)) {
      return(NULL)
    }
  }
  # the rows no branch takes keep the variables: `.else = tibble(a = a, ...)`
  keep <- cg_call("tibble::tibble", stats::setNames(rlang::syms(vars), vars))
  call <- case_call(cl, frames, other_frame %||% keep)
  if (!is.null(guard)) {
    g <- if (is.character(guard)) rlang::sym(guard) else guard
    call <- case_call(list(g), list(call), keep)
  }
  res <- stats::setNames(list(call), "")
  res
}

# The guard of the rows where the THEN statement of `if cond then` runs inside
# `guard`: the condition is evaluated only on the rows of `guard`
# (sas_if_else()) when it may have an effect.
guard_cond_lang <- function(cond, guard, cx) {
  gen <- function() rlang::call2("sas_true", gen_lang(sc_cond(cond), cx))
  if (is.null(guard)) {
    return(cg_guard_cond(gen(), cx))
  }
  old <- cx$inexact
  cx$inexact <- FALSE
  snap <- ct_snapshot()
  c1 <- gen()
  cx$inexact <- old
  # (also a condition without effects: it is evaluated on the guard's rows only)
  f <- mask_rows_lang(c1, cx)
  if (is.null(f)) {
    if (!if_effect_free(c1)) {
      ct_restore(snap)
      c1 <- gen()
    }
    return(and_guard(guard, cg_guard_cond(c1, cx)))
  }
  case_call(list(rlang::sym(guard)), list(cg_guard_cond(f, cx)), FALSE)
}

# An IF / ELSE IF chain (or a SELECT group) whose branches all assign `v`, as
# one sas_if_else() / sas_select() call: each condition is evaluated on the rows
# not decided by the earlier ones, each value on the rows of its branch.  `conds`: the
# condition ASTs (or, for a SELECT group, functions giving the generated
# condition); `vals` / `default`: the branches, generated by `gen_val`.  NULL
# when a value cannot be subset (mask_rows_lang()): chain_all_item() then
# generates the chain.
masked_chain_item <- function(
  v,
  conds,
  vals,
  default,
  guard,
  cx,
  gen_val,
  select = FALSE,
  sel_form = NULL,
  at = NULL
) {
  old <- cx$inexact
  on.exit(cx$inexact <- old)
  cx$inexact <- FALSE
  # (when NULL is returned the caller generates the chain again)
  snap <- ct_snapshot()
  on.exit(if (is.null(res)) ct_restore(snap), add = TRUE)
  res <- NULL
  cl <- lapply(conds, function(c) {
    if (is.function(c)) c() else rlang::call2("sas_true", gen_lang(sc_cond(c), cx))
  })
  vl <- lapply(vals, gen_val)
  dl <- if (is.null(default)) NULL else gen_val(default)
  vm <- lapply(vl, mask_rows_lang, cx = cx)
  dm <- if (is.null(default)) NULL else mask_rows_lang(dl, cx)
  if (any(vapply(vm, is.null, logical(1))) || !is.null(default) && is.null(dm)) {
    return(NULL)
  }
  # a SELECT (expr) group whose expression and WHEN values have no effects:
  # the value form of sas_select() (the expression evaluated once per row)
  wv <- if (!is.null(sel_form)) sel_form$cache$v
  use_sel <- !is.null(wv) &&
    length(wv) == length(vm) &&
    (is.null(guard) || !is.null(mask_rows_lang(sel_form$sel, cx))) &&
    all(vapply(
      unlist(wv, recursive = FALSE),
      function(x) if_effect_free(x) && !is.null(mask_rows_lang(x, cx)),
      logical(1)
    ))
  # the first condition over every row (without a guard) as it is; the others
  # on the rows still undecided; one without effects that cannot be subset is
  # computed over every row first, as a column of its own
  cm <- if (use_sel) {
    list()
  } else {
    Map(
      function(x, k) {
        if (k == 1L && is.null(guard)) {
          return(x)
        }
        m <- mask_rows_lang(x, cx)
        if (!is.null(m)) {
          return(m)
        }
        if (!if_effect_free(x)) {
          return(NULL)
        }
        x
      },
      cl,
      seq_along(cl)
    )
  }
  if (any(vapply(cm, is.null, logical(1)))) {
    return(NULL)
  }
  for (k in seq_along(cm)) {
    if (!(k == 1L && is.null(guard)) && is.null(mask_rows_lang(cm[[k]], cx))) {
      cx$n_tmp <- cx$n_tmp + 1L
      tmp <- paste0(".k", cx$n_tmp)
      add_stage(cx, "mutate", stats::setNames(list(cm[[k]]), tmp))
      cm[[k]] <- rlang::sym(tmp)
    }
  }
  keep <- rlang::sym(v)
  call <- if (use_sel) {
    case_call(wv, vm, if (is.null(default)) keep else dm, TRUE, sel_form$sel, at = at)
  } else {
    case_call(cm, vm, if (is.null(default)) keep else dm, select, at = if (select) at else NULL)
  }
  if (!is.null(guard)) {
    # the chain on the rows of the guard; the other rows keep their value
    g <- if (is.character(guard)) rlang::sym(guard) else guard
    call <- case_call(list(g), list(call), keep)
  }
  res <- stats::setNames(list(call), v)
  res
}

# The condition of a WHEN clause; `sel`: the SELECT expression (NULL when
# there is none).
when_cond_lang <- function(w, sel, cx) {
  when_cond_build(lapply(w$values, gen_lang, cx = cx), sel)
}

# The condition of a WHEN clause of the generated values `vals`.
when_cond_build <- function(vals, sel) {
  if (!is.null(sel)) {
    return(rlang::call2("sas_true", rlang::call2("sas_in", sel, cg_call("list", vals))))
  }
  conds <- lapply(vals, function(v) rlang::call2("sas_true", v))
  if (length(conds) == 1) {
    return(conds[[1]])
  }
  rlang::call2("(", Reduce(function(a, b) rlang::call2("|", a, b), conds))
}

gen_vec_select <- function(s, guard, cx) {
  an <- cx$an
  at <- if (isTRUE(s$has_otherwise)) {
    NULL
  } else {
    cg_at(s$end_line %||% s$line, s$end_col)
  }
  bodies <- c(lapply(s$whens, `[[`, "body"), list(s$otherwise))
  all_assign <- all(vapply(
    bodies,
    function(b) b$stmt == "assign" && b$target$node == "var",
    logical(1)
  ))
  sel <- if (is.null(s$expr)) NULL else gen_lang(s$expr, cx)
  old <- cx$inexact
  on.exit(cx$inexact <- old)
  cx$inexact <- TRUE
  if (
    all_assign &&
      length(unique(vapply(bodies, function(b) b$target$name, ""))) == 1 &&
      !stmt_has_lag(s)
  ) {
    v <- bodies[[1]]$target$name
    # (the SELECT expression is repeated in each WHEN condition: only without
    # effects can it be evaluated once per condition)
    if (is.null(sel) || sc_effect_free(sel)) {
      # (the generated WHEN values are kept for the value form of sas_select())
      wc <- new.env(parent = emptyenv())
      wc$v <- list()
      item <- masked_chain_item(
        v,
        lapply(seq_along(s$whens), function(k) {
          function() {
            vl <- lapply(s$whens[[k]]$values, gen_lang, cx = cx)
            wc$v[[k]] <- vl
            when_cond_build(vl, sel)
          }
        }),
        lapply(s$whens, `[[`, "body"),
        s$otherwise,
        guard,
        cx,
        function(a) {
          coerce_var_lang(deep_arith_final(gen_lang(a$value, cx), cx, guard, s$line), v, cx)
        },
        select = TRUE,
        sel_form = if (!is.null(sel)) list(sel = sel, cache = wc),
        at = at
      )
      if (!is.null(item)) {
        add_stage(cx, "mutate", item)
        return(invisible())
      }
    }
    conds <- lapply(s$whens, when_cond_lang, sel = sel, cx = cx)
    vals <- lapply(s$whens, function(w) {
      coerce_var_lang(deep_arith_final(gen_lang(w$body$value, cx), cx, guard, s$line), v, cx)
    })
    default <- coerce_var_lang(
      deep_arith_final(gen_lang(s$otherwise$value, cx), cx, guard, s$line),
      v,
      cx
    )
    add_stage(
      cx,
      "mutate",
      chain_all_item(v, conds, vals, default, guard, cx, select = TRUE, at = at)
    )
    return(invisible())
  }
  if (!is.null(sel)) {
    cx$n_tmp <- cx$n_tmp + 1L
    tmp <- paste0(".s", cx$n_tmp)
    add_stage(cx, "mutate", stats::setNames(list(sel), tmp))
    sel <- rlang::sym(tmp)
  }
  # each WHEN clause: its guard, its statement, the guard of the rest; then
  # OTHERWISE under the rest; the setting holds until then
  b <- new.env(parent = emptyenv())
  b$rem <- guard
  kids <- unlist(
    lapply(s$whens, function(w) {
      list(
        gv_act(function() {
          b$g <- new_guard(cx)
          add_stage(
            cx,
            "mutate",
            stats::setNames(
              list(and_guard(b$rem, cg_guard_cond(when_cond_lang(w, sel, cx), cx))),
              b$g
            )
          )
        }),
        gv_defer(function() gv_stmt(w$body, b$g, cx)),
        gv_act(function() {
          r <- new_guard(cx)
          add_stage(
            cx,
            "mutate",
            stats::setNames(list(and_guard(b$rem, rlang::call2("!", rlang::sym(b$g)))), r)
          )
          b$rem <- r
        })
      )
    }),
    recursive = FALSE
  )
  on.exit()
  ast_open(c(kids, list(gv_defer(function() gv_stmt(s$otherwise, b$rem, cx)))), function(v) {
    cx$inexact <- old
    NULL
  })
}

# L3: explicit PDV loop ---------------------------------------------------

# An iteration that executes no SET, MERGE or INPUT statement stops the step
# (sas_rt_loop_unread()), whatever the condition that skipped the read; its
# explicit OUTPUT statements run and DELETE (or a subsetting IF) only drops
# its observation.  A STOP statement ends the step before (no NOTE).  Known
# shapes: every reading statement runs at the top level of the step, in the
# branches of IF statements or in DO blocks and loops (an iteration that does
# not run a DO WHILE body reads nothing, the DOW pattern); no RETURN statement.
# Returns NULL for a known shape, otherwise what is not supported (failed
# loud only when such an iteration happens).
loop_read_why <- function(stmts) {
  readers <- c("set", "merge", "update", "input")
  if (has_stmt(stmts, "return")) {
    return(
      "a RETURN statement in a DATA step with an iteration that executed no SET, MERGE or INPUT statement"
    )
  }
  known <- function(s) {
    if (s$stmt %in% readers || !has_stmt(list(s), readers)) {
      return(TRUE)
    }
    if (s$stmt %in% c("if", "do")) {
      return(all(vapply(stmt_children(s), known, logical(1))))
    }
    FALSE
  }
  if (!all(vapply(stmts, known, logical(1)))) {
    return(
      "a DATA step iteration that executed no SET, MERGE or INPUT statement when a reading statement is in a SELECT group"
    )
  }
  NULL
}

# The SET, MERGE and UPDATE readers of `readers` that drive the iterations of
# the step: not a POINT= reader and not a reader that never runs, in the
# THEN branch of an IF whose condition is a constant false value (`if 0 then
# set have;`, which only defines the variables).
driving_readers <- function(readers, stmts) {
  dead <- list()
  false_const <- function(e) {
    identical(e$node, "missing") || (identical(e$node, "num") && identical(as.numeric(e$value), 0))
  }
  walk <- function(ss) {
    for (s in ss) {
      if (identical(s$stmt, "if") && false_const(s$cond)) {
        dead <<- c(dead, list(s$then))
        if (!is.null(s[["else"]])) walk(list(s[["else"]]))
      } else {
        walk(stmt_children(s))
      }
    }
  }
  walk(stmts)
  in_dead <- function(r) has_stmt_node(dead, r)
  Filter(function(r) is.null(r$point) && !in_dead(r), readers)
}

has_stmt_node <- function(stmts, node) {
  any(vapply(
    stmts,
    function(s) identical(s, node) || has_stmt_node(stmt_children(s), node),
    NA
  ))
}

# The L3 step: a list of [cgi()] items.
gen_row_step <- function(an) {
  cx <- new_cx("row", an)
  rd <- if (length(an$readers) > 0) an$readers[[1]] else NULL
  L <- list()
  add <- function(...) L <<- c(L, lapply(list(...), function(x) if (is.language(x)) cgi(x) else x))

  has_input <- any(vapply(an$readers, function(r) r$stmt == "input", logical(1)))
  if (has_input) {
    add(cgi_assign(".inf", cgi(infile_open_lang(an))))
  }
  # each SET or MERGE statement owns a reader (`.r`, `.r2` ... for SET, `.m`
  # ... for MERGE; sas_rt_set_reader(), sas_rt_merge_reader()): its input here, the
  # reader object after the PDV
  ds_readers <- Filter(function(r) r$stmt %in% c("set", "merge", "update"), an$readers)
  n_notes <- 0L
  rd_objs <- list()
  for (r in ds_readers) {
    rs <- function(base) rlang::sym(rd_name(base, r))
    notes <- if (length(ds_readers) > 1L) list(notes = cg_val(n_notes + seq_along(r$datasets)))
    if (r$stmt == "set") {
      pcx <- new_cx("vec", an)
      if (rd$stmt != "input" && is.null(r$point)) {
        add_input_stages(pcx, include_n = FALSE, rd = r)
      }
      add(render_pipeline(rd_name(".in", r), source_item(an, r), pcx$stages))
      ahead <- if (!is.null(r$by_spec) && length(r$datasets) == 1L) list(ahead = TRUE)
      rd_objs <- c(
        rd_objs,
        list(rlang::call2(
          "<-",
          rs(".r"),
          rlang::call2("sas_rt_set_reader", rs(".in"), !!!c(notes, ahead))
        ))
      )
    } else if (r$stmt == "update") {
      # UPDATE: the observations of the step, each master observation with the
      # transactions of its BY group applied (sas_rt_update_reader())
      srcs <- lapply(r$datasets, ds_read_code, an = an, where = an$dsir$slots$where$effective)
      add(cgi(rlang::call2("<-", rs(".m_in"), cg_call("list", lapply(srcs, `[[`, "lang")))))
      rd_objs <- c(
        rd_objs,
        list(rlang::call2(
          "<-",
          rs(".u"),
          rlang::call2(
            "sas_rt_update_reader",
            rs(".m_in"),
            by = cg_val(r$by_spec$vars),
            descending = cg_val(r$by_spec$descending),
            !!!c(
              if (identical(r$updatemode, "nomissingcheck")) list(missing = TRUE),
              # the order of the iterations of a duplicate master observation
              # is not known: fail loud where it shows
              if (
                has_stmt(an$stmts, "output") ||
                  any(startsWith(an$uses, "first.") | startsWith(an$uses, "last."))
              ) {
                list(strict_dups = TRUE)
              },
              list(line = as.integer(r$line))
            )
          )
        ))
      )
    } else {
      srcs <- lapply(r$datasets, ds_read_code, an = an, where = an$dsir$slots$where$effective)
      merged_vars <- unique(vctrs::list_unchop(
        lapply(r$datasets, `[[`, "out_names"),
        ptype = character(),
        name_spec = rlang::zap()
      ))
      add(cgi(rlang::call2("<-", rs(".m_in"), cg_call("list", lapply(srcs, `[[`, "lang")))))
      in_vars <- vapply(r$datasets, function(d) d$options$in_var %||% NA_character_, "")
      # a MERGE that is not the step's only reader at its top level may stop
      # before its last observation: the read counts are known only when it
      # read all of them (`check`)
      check <- if (length(ds_readers) > 1L || !any(vapply(an$stmts, identical, NA, r))) {
        list(check = as.integer(r$line))
      }
      rd_objs <- c(
        rd_objs,
        list(rlang::call2(
          "<-",
          rs(".m"),
          rlang::call2(
            "sas_rt_merge_reader",
            rs(".m_in"),
            by = cg_val(r$by_spec$vars),
            descending = cg_val(r$by_spec$descending),
            reset = merge_reset_lang(merged_vars, an),
            !!!c(if (!all(is.na(in_vars))) list(in_vars = cg_val(in_vars)), check, notes)
          )
        ))
      )
    }
    n_notes <- n_notes + length(r$datasets)
  }
  for (arr in an$arrays) {
    if (arr$temporary) {
      miss <- if (arr$type == "char") char_const_lang("", arr$len) else NA_real_
      vals <- lapply(seq_len(arr$dim), function(k) {
        if (!is.null(arr$init) && k <= length(arr$init)) {
          if (arr$type == "char") {
            char_const_lang(arr$init[[k]], arr$len)
          } else {
            cg_num(arr$init[[k]])
          }
        } else {
          miss
        }
      })
      add(rlang::call2("<-", rlang::sym(paste0(".ta_", arr$name)), rlang::call2("c", !!!vals)))
    } else {
      add(rlang::call2("<-", rlang::sym(paste0(".arr_", arr$name)), cg_val(arr$elems)))
      if (!is.null(arr$elem_lens)) {
        add(rlang::call2(
          "<-",
          rlang::sym(paste0(".arrlen_", arr$name)),
          cg_val(as.integer(arr$elem_lens))
        ))
      }
    }
  }

  pdv_order <- union(an$order, c("_error_", "_n_"))
  # END=, IN= and POINT= variables start at 0, FIRST. and LAST. at 1 (seen before the
  # first read: statements before SET, the DOW loop)
  zero_auto <- unlist(lapply(an$readers, function(r) {
    c(r$end, r$point, unlist(lapply(r$datasets, function(d) d$options$in_var)))
  }))
  pdv_vals <- lapply(pdv_order, function(v) {
    inf <- an$info[[v]]
    if (is.null(inf) || inf$kind == "auto") {
      return(
        if (v == "_error_" || v %in% zero_auto) {
          0
        } else if (grepl("^(first|last)[.]", v)) {
          1
        } else {
          NA_real_
        }
      )
    }
    proto_lang(inf, use_init = isTRUE(inf$retained))
  })
  add(cgi(
    rlang::call2("<-", rlang::sym("pdv"), cg_call("list", stats::setNames(pdv_vals, pdv_order))),
    paste0(
      "pdv <- list(\n",
      paste0("  ", r_name(pdv_order), " = ", vapply(pdv_vals, cg_text, ""), collapse = ",\n"),
      "\n)"
    )
  ))
  dump_vars <- setdiff(an$order, c("_error_", "_n_"))
  # looked up once for all variables (hashed matches, not a scan per variable)
  disp_of <- function(vars) {
    infs <- list_lookup(an$info, vars)
    vapply(seq_along(vars), function(j) infs[[j]]$disp %||% vars[j], "")
  }
  dump_names <- disp_of(dump_vars)
  is_flag <- startsWith(dump_vars, "first.") | startsWith(dump_vars, "last.")
  if (any(is_flag)) {
    base <- sub("^[^.]*[.]", "", dump_vars[is_flag])
    dump_names[is_flag] <- paste0(
      toupper(sub("[.].*$", "", dump_vars[is_flag])),
      ".",
      disp_of(base)
    )
  }
  dump_fmts <- Filter(
    Negate(is.null),
    lapply(stats::setNames(dump_vars, dump_vars), function(v) an$formats[[v]])
  )
  dump_spec <- rlang::call2(
    "sas_rt_dump_spec",
    cg_val(dump_vars),
    cg_val(dump_names),
    if (length(dump_fmts) == 0) {
      quote(list())
    } else {
      cg_val(lapply(dump_fmts, function(f) f[c("name", "w", "d", "char", "text")]))
    }
  )
  for (r in ds_readers) {
    if (is.null(r$nobs)) {
      next
    }
    nobs <- Reduce(
      function(a, b) rlang::call2("+", a, b),
      lapply(vapply(r$datasets, `[[`, "", "name"), function(nm) {
        rlang::expr(nrow(work[[!!nm]]))
      })
    )
    add(rlang::call2("<-", pdv_ref(r$nobs), nobs))
  }
  reset_vars <- an$order[which(vapply(
    list_lookup(an$info, an$order),
    function(inf) inf$kind == "data" && !isTRUE(inf$retained),
    NA
  ))]
  for (x in rd_objs) {
    add(x)
  }
  # an object whose OUTPUT data set is written at the end of the step exists
  # also when its DECLARE did not run; every declared object starts
  # uninitialized (NULL for a hash object, FALSE for a hash iterator): a
  # method call before its DECLARE ran is an execution-time ERROR
  # (hash_uninit())
  for (ob in unique(vapply(an$hash_outputs, `[[`, "", "obj"))) {
    add(assign_lang(obj_sym(ob), NULL))
  }
  for (d in declared_objects(an$stmts)) {
    add(assign_lang(obj_sym(d$name), if (identical(d$class, "hiter")) FALSE))
  }
  # the step state (sas_rt_step_state()): the PDV prototype, the values each
  # iteration resets, the variables of each output data set, the error dump,
  # the readers (an iteration that ran none of them ends the step); from here
  # on the PDV is the state's environment
  outputs <- lapply(an$dsir$slots$outputs, function(o) cg_val(o$vars))
  rd_sym <- function(r) rlang::sym(rd_name(switch(r$stmt, set = ".r", update = ".u", ".m"), r))
  rd_syms <- c(lapply(ds_readers, rd_sym), if (has_input) list(quote(.inf)))
  # the readers whose observations drive the iterations (the rows the output
  # buffers start with, whether the loop is compiled): not POINT= readers,
  # not the reader of `if 0 then set`
  drive <- lapply(driving_readers(ds_readers, an$stmts), rd_sym)
  implicit_output <- length(an$dsir$slots$outputs) > 0 && !has_stmt(an$stmts, "output")
  add(rlang::call2(
    "<-",
    rlang::sym(".st"),
    rlang::call2(
      "sas_rt_step_state",
      quote(pdv),
      !!!c(
        if (length(reset_vars)) list(reset = cg_val(reset_vars)),
        if (length(outputs)) list(outputs = cg_call("list", outputs)),
        list(dump = dump_spec),
        if (length(rd_syms)) list(readers = cg_call("list", rd_syms)),
        if (has_input) list(inf = quote(.inf)),
        if (length(drive)) list(drive = cg_call("list", drive)),
        if (implicit_output) list(implicit = TRUE),
        if (!is.null(why <- loop_read_why(an$stmts))) list(why = why)
      )
    )
  ))
  add(quote(pdv <- .st$pdv))
  if (an$lag_sites > 0) {
    add(quote(.lags <- new.env()))
  }

  cx$sync_each <- "_error_" %in% an$uses || has_stmt(an$stmts, c("put", "call", "file", "input"))
  body <- gen_row_block(an$stmts, cx)
  # DELETE, RETURN and the subsetting IF leave the iteration's statements:
  # they run in a one-pass block whose `break` ends the iteration
  exits <- has_stmt(an$stmts, row_exit_stmts)
  if (exits) {
    body <- list(rlang::call2("repeat", brace(c(body, list(quote(break))))))
  }
  # the loop: begin the iteration, run the step's statements, end the
  # iteration (sas_rt_iter_end(): the error dump, the implicit OUTPUT, the
  # end of the step)
  end_args <- c(
    list(quote(.st)),
    if (exits) list(quote(.status)),
    if (implicit_output) list(output = TRUE)
  )
  loop <- c(
    list(if (exits) quote(.status <- sas_rt_iter_begin(.st)) else quote(sas_rt_iter_begin(.st))),
    body,
    list(rlang::call2("if", rlang::call2("sas_rt_iter_end", !!!end_args), quote(break)))
  )
  add(cgi(rlang::call2("sas_rt_step_loop", quote(.st), rlang::call2("repeat", brace(loop)))))
  if (length(ds_readers)) {
    add(quote(sas_rt_step_end(.st)))
  }
  # the data sets of hash object OUTPUT calls
  for (o in an$hash_outputs) {
    add(work_assign(o$name, cgi(rlang::call2("sas_rt_hash_written", obj_sym(o$obj), o$name))))
  }
  for (k in seq_along(an$dsir$slots$outputs)) {
    o <- an$dsir$slots$outputs[[k]]
    x <- cgi(rlang::call2("sas_rt_step_output", rlang::sym(".st"), k))
    if (any(o$vars != o$out_names)) {
      x <- cgi_pipe(x, select_lang(o), sep = " |>\n  ")
    }
    add(work_assign(o$name, x))
  }
  structure(L, stmt_code = cx$stmt_code)
}

# The L3 statement emitters return lists of language objects.

# The name of a reader's run-time object: `.r` for the first SET or MERGE
# statement of the step, `.r2` for the second one ...
rd_name <- function(base, r) {
  if (identical(r$ds_k, 1L) || is.null(r$ds_k)) base else paste0(base, r$ds_k)
}

pdv_ref <- function(v) rlang::call2("$", rlang::sym("pdv"), rlang::sym(v))
assign_lang <- function(target, value) rlang::call2("<-", target, value)

# The lines `value` appended to the sink `sink` (".log", ".fput") of a PUT
# statement that runs once per row: unnamed lines grow the vector in place
# (`x[length(x) + i] <- v`, the same result as `x <- c(x, v)`, which copied
# the whole sink every row: time n^2 in the lines written); lines with names
# (the messages of a PDV dump) are combined with c() as before.
sink_append_langs <- function(sink, value) {
  s <- rlang::sym(sink)
  list(
    assign_lang(quote(.sas_put), value),
    rlang::call2(
      "if",
      quote(is.null(names(.sas_put))),
      rlang::call2(
        "<-",
        rlang::call2(
          "[",
          s,
          rlang::call2("+", rlang::call2("length", s), quote(seq_along(.sas_put)))
        ),
        quote(.sas_put)
      ),
      assign_lang(s, rlang::call2("c", s, quote(.sas_put)))
    )
  )
}
brace <- function(body) rlang::call2("{", !!!body)
err_sync <- function() quote(sas_rt_err_sync(pdv))

coerce_lang <- function(x, type, len) {
  if (type == "char") rlang::call2("sas_as_char", x, as.integer(len)) else x
}
coerce_var_lang <- function(x, name, cx) {
  inf <- cx_info(cx, name)
  coerce_lang(x, inf$type, inf$len)
}

# `cx$an$info[[name]]` through an index built once per code generation (the
# list lookup scans the names: once per assignment it took time n^2 in the
# number of variables).  The analysis is not changed while code is generated.
cx_info <- function(cx, name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    return(cx$an$info[[name]])
  }
  ix <- cx$info_ix
  if (is.null(ix)) {
    info <- cx$an$info
    ix <- new.env(hash = TRUE, parent = emptyenv(), size = max(29L, length(info)))
    nm <- names(info)
    # the first of a repeated name, as `[[` gives
    keep <- which(!is.na(nm) & nzchar(nm) & !duplicated(nm))
    for (k in keep) {
      assign(nm[[k]], info[[k]], envir = ix)
    }
    cx$info_ix <- ix
  }
  ix[[name]]
}

gen_row_block <- function(stmts, cx) {
  # `_ERROR_` and the NOTEs of a statement are synced after it when the step
  # reads `_ERROR_` or writes lines of its own (PUT, CALL routines) between
  # them; otherwise once at the end of the iteration
  sync_each <- cx$sync_each %||% TRUE
  unlist(
    lapply(stmts, function(s) {
      code <- gen_row_stmt(s, cx)
      cx_note_stmt(cx, s, code)
      if (
        sync_each && length(code) > 0 && !s$stmt %in% c("if", "do", "select") && stmt_may_error(s)
      ) {
        code <- c(code, list(err_sync()))
      }
      code
    }),
    recursive = FALSE
  ) %||%
    list()
}

# The display lines of L3 statements (2-space indentation, as the rest of the
# generated text).
row_lines <- function(objs) {
  unlist(lapply(objs, function(x) strsplit(cg_deparse(x), "\n", fixed = TRUE)[[1]]))
}

# A condition whose evaluation may raise a data error: evaluate it first so
# _ERROR_ is set before the branch runs.
row_cond <- function(e, cx, out_name) {
  if (!expr_may_error(e)) {
    return(list(pre = list(), cond = rlang::call2("sas_true", gen_lang(e, cx))))
  }
  cx$n_tmp <- cx$n_tmp + 1L
  v <- rlang::sym(paste0(".c", cx$n_tmp))
  list(
    pre = list(assign_lang(v, rlang::call2("sas_true", gen_lang(e, cx))), err_sync()),
    cond = v
  )
}

gen_row_stmt <- function(s, cx) {
  pre <- hoist_methods(s, cx)
  code <- c(pre, gen_row_stmt1(s, cx))
  # a loop (an iterative DO, a SELECT that holds LEAVE) left by DELETE or
  # RETURN: the iteration's block is left too
  loop <- (s$stmt == "do" && s$kind != "block") || (s$stmt == "select" && select_ctl(s, "leave"))
  if (loop && has_stmt(list(s), row_exit_stmts)) {
    code <- c(code, list(quote(if (.status != "ok") break)))
  }
  code
}

# The statements that end an iteration as control flow: `.status` says how,
# `break` leaves the iteration's one-pass block (gen_row_step()).
row_exit_stmts <- c("delete", "return", "subset_if")
exit_lang <- function(status) {
  list(rlang::call2("<-", quote(.status), status), quote(break))
}

# The character lengths of the data set of DATASET: (a quoted name of a WORK
# data set), for the WARNING about multiple lengths.
declare_lengths <- function(s, an) {
  ds <- Find(function(a) identical(a$tag, "dataset"), s$args)
  if (is.null(ds)) {
    return(list())
  }
  if (!identical(ds$value$node, "str")) {
    abort_unsupported("DATASET: other than a quoted data set name", s$line)
  }
  d <- s$ds_read
  if (!is.null(d)) {
    # with data set options: the data set as SET reads it (ds_code()), read
    # when DEFINEDONE loads it; the lengths of its variables by their new names
    m <- an$meta[[d$name]]
    types <- descriptor_lookup(m, "types", d$vars)
    ch <- d$vars[vapply(types, identical, NA, "char")]
    lens <- stats::setNames(
      lapply(descriptor_lookup(m, "lengths", ch), as.integer),
      d$out_names[match(ch, d$vars)]
    )
    load <- ds_code(d, list(arrays = list()))$lang
    return(list(
      .work = quote(work),
      .lengths = cg_call("c", lens),
      .load = cg_fn(list(), load),
      .vars = cg_val(d$out_names)
    ))
  }
  nm <- tolower(trimws(ds$value$value))
  m <- an$meta[[nm]]
  if (is.null(m)) {
    abort_unsupported(
      paste0("DATASET: '", ds$value$value, "' (not a WORK data set of the program)"),
      s$line
    )
  }
  types <- descriptor_lookup(m, "types")
  ch <- m@names[vapply(types, identical, NA, "char")]
  lens <- lapply(descriptor_lookup(m, "lengths", ch), as.integer)
  list(.work = quote(work), .lengths = cg_call("c", stats::setNames(lens, ch)))
}

# Component objects: `.h_<name>` holds the hash object of DECLARE HASH name.
obj_sym <- function(name) rlang::sym(paste0(".h_", name))

# The DECLARE statements of `stmts` (also in their blocks), one per object.
declared_objects <- function(stmts) {
  ds <- unlist(
    lapply(stmts, function(s) {
      stmt_collect(
        s,
        function(x) if (identical(x$stmt, "declare")) list(x) else list(),
        ptype = list()
      )
    }),
    recursive = FALSE
  )
  ds[!duplicated(vapply(ds, `[[`, "", "name"))]
}
obj_site <- function(e) paste(e$obj, e$method, e$line, e$col %||% 0L)

# The call of a component object method: the PDV after it (the return code
# stays in the object, sas_rt_hash_rc()).
method_call_lang <- function(e, cx, stmt = FALSE) {
  args <- lapply(e$args, function(a) {
    # HAS_NEXT and HAS_PREV set the variable of RESULT: (its name)
    if (
      e$method %in%
        c("has_next", "has_prev") &&
        identical(a$tag, "result") &&
        identical(a$value$node, "var")
    ) {
      return(a$value$name)
    }
    gen_lang(a$value, cx)
  })
  names(args) <- vapply(e$args, function(a) a$tag %||% "", "")
  if (all(!nzchar(names(args)))) {
    names(args) <- NULL
  }
  # (a statement whose call can fail: .stmt)
  fails <- stmt &&
    e$method %in%
      c(
        "add",
        "find",
        "check",
        "replace",
        "remove",
        "find_next",
        "find_prev",
        "first",
        "last",
        "next",
        "prev"
      )
  call_args <- c(
    list(obj_sym(e$obj), e$method, quote(pdv)),
    args,
    if (fails) list(.stmt = TRUE),
    if (!is.null(e$col)) cg_at(e$line, e$col)
  )
  rlang::call2("sas_rt_hash_call", !!!call_args)
}

# A method call in the value of an assignment or in the condition of IF runs
# before the statement; the expression reads its return code. Only where
# nothing else in the expression reads a variable that the call could change
# (the order of evaluation is kept); otherwise not supported.
hoist_methods <- function(s, cx) {
  ex <- switch(s$stmt, assign = list(s$value), "if" = , subset_if = list(s$cond), NULL)
  if (is.null(ex)) {
    return(list())
  }
  calls <- list()
  walk_expr(ex[[1]], function(x) if (identical(x$node, "method")) calls[[length(calls) + 1L]] <<- x)
  if (!length(calls)) {
    return(list())
  }
  if (length(calls) > 1L) {
    abort_unsupported("several method calls in one statement", s$line)
  }
  e <- calls[[1]]
  rest <- ex[[1]]
  others <- character()
  walk_expr(rest, function(x) if (identical(x$node, "var")) others <<- c(others, x$name))
  arg_reads <- unlist(lapply(e$args, function(a) expr_reads(a$value)))
  # a CHECK without arguments changes no variable: it may run before the
  # other operands are read, unless its current item can be seen (a step
  # that moves through a key's items)
  pure <- identical(e$method, "check") && !length(e$args) && !steps_items_walk(cx)
  if (
    !pure &&
      (length(setdiff(others, arg_reads)) ||
        (s$stmt == "assign" && !identical(ex[[1]], e) && length(others)))
  ) {
    abort_unsupported(
      paste0("a ", toupper(e$method), " method call in an expression that also reads variables"),
      s$line
    )
  }
  cx$hoisted[[obj_site(e)]] <- TRUE
  list(method_call_lang(e, cx))
}

# Does the step call a method that reads or moves the current item of a
# hash object (FIND_NEXT, FIND_PREV, HAS_NEXT, HAS_PREV, REMOVEDUP,
# REPLACEDUP)?  Found once per step (kept in `cx`).
steps_items_walk <- function(cx) {
  if (is.null(cx$items_walk)) {
    m <- c("find_next", "find_prev", "has_next", "has_prev", "removedup", "replacedup")
    cx$items_walk <- stmt_any(cx$an$stmts, function(x) {
      hit <- FALSE
      for (ex in Filter(Negate(is.null), stmt_exprs(x))) {
        walk_expr(ex, function(y) if (identical(y$node, "method") && y$method %in% m) hit <<- TRUE)
      }
      hit
    })
  }
  cx$items_walk
}

gen_row_stmt1 <- function(s, cx) {
  an <- cx$an
  g <- function(e) gen_lang(e, cx)
  switch(
    s$stmt,
    declare = if (identical(s$new, FALSE)) {
      # DECLARE without arguments: the object is declared, not created
      list(assign_lang(obj_sym(s$name), if (identical(s$class, "hiter")) FALSE))
    } else if (s$class == "hiter") {
      list(assign_lang(
        obj_sym(s$name),
        rlang::call2("sas_rt_hiter_new", obj_sym(s$hash), .line = as.integer(s$line))
      ))
    } else {
      args <- lapply(s$args, function(a) g(a$value))
      names(args) <- vapply(s$args, function(a) a$tag %||% "", "")
      if (length(args) && any(!nzchar(names(args)))) {
        abort_unsupported("a DECLARE HASH argument without its tag", s$line)
      }
      list(assign_lang(
        obj_sym(s$name),
        rlang::call2(
          "sas_rt_hash_new",
          !!!c(args, declare_lengths(s, an), list(.line = as.integer(s$line)))
        )
      ))
    },
    method = list(method_call_lang(s$call, cx, stmt = TRUE)),
    assign = {
      if (s$target$node == "var") {
        v <- s$target$name
        list(assign_lang(var_lang(v, cx), coerce_var_lang(g(s$value), v, cx)))
      } else {
        arr <- an$arrays[[s$target$name]]
        if (is.null(arr$elem_lens)) {
          list(assign_lang(
            gen_array_lang(s$target, cx),
            coerce_lang(g(s$value), arr$type, arr$len)
          ))
        } else {
          # character elements of different lengths: the value takes the
          # length of the element the subscript selects (evaluated once)
          cx$n_tmp <- cx$n_tmp + 1L
          k <- rlang::sym(paste0(".c", cx$n_tmp))
          lens <- rlang::call2("[", rlang::sym(paste0(".arrlen_", arr$name)), k)
          list(
            assign_lang(k, gen_array_idx(s$target, cx)),
            assign_lang(
              gen_array_lang(s$target, cx, idx = k),
              rlang::call2("sas_as_char", g(s$value), lens)
            )
          )
        }
      }
    },
    sum = {
      ref <- if (identical(s$target$node, "array_ref")) {
        gen_array_lang(s$target, cx)
      } else {
        var_lang(s$target$name, cx)
      }
      list(assign_lang(ref, rlang::call2("sas_rt_sum_stmt", ref, g(s$value))))
    },
    substr_assign = {
      ref <- var_lang(s$var, cx)
      lhs <- cg_call(
        "sas_fn_substr",
        c(
          list(ref, g(s$pos), if (is.null(s$len)) NULL else g(s$len)),
          cg_at(s$line, s$col)
        )
      )
      list(assign_lang(lhs, g(s$value)))
    },
    "if" = {
      rc <- row_cond(sc_cond(s$cond), cx)
      then <- brace(gen_row_block(list(s$then), cx))
      out <- if (is.null(s[["else"]])) {
        rlang::call2("if", rc$cond, then)
      } else {
        rlang::call2("if", rc$cond, then, brace(gen_row_block(list(s[["else"]]), cx)))
      }
      c(rc$pre, list(out))
    },
    subset_if = list(rlang::call2(
      "if",
      rlang::call2("!", rlang::call2("sas_true", g(sc_cond(s$cond)))),
      brace(exit_lang("delete"))
    )),
    stop = list(quote(sas_rt_stop_step(stmt = TRUE))),
    "return" = exit_lang("return"),
    delete = exit_lang("delete"),
    leave = list(quote(break)),
    continue = list(quote(next)),
    do = gen_row_do(s, cx),
    select = gen_row_select(s, cx),
    # the readers change the PDV (an environment) in place
    set = if (!is.null(s$point)) {
      list(rlang::call2(
        "sas_rt_set_point",
        rlang::sym(rd_name(".r", s)),
        quote(pdv),
        pdv_ref(s$point)
      ))
    } else {
      list(rlang::call2("sas_rt_set_next", rlang::sym(rd_name(".r", s)), quote(pdv)))
    },
    input = c(
      list(rlang::expr(sas_rt_input_stmt(.inf, pdv, !!input_spec_lang(s, an)))),
      if (!is.null(an$infile$opts$end)) {
        list(assign_lang(pdv_ref(an$infile$opts$end), quote(sas_rt_input_at_end(.inf))))
      }
    ),
    update = c(
      list(rlang::call2("sas_rt_set_next", rlang::sym(rd_name(".u", s)), quote(pdv))),
      if (!is.null(s$end)) {
        list(assign_lang(
          pdv_ref(s$end),
          rlang::call2("sas_rt_update_at_end", rlang::sym(rd_name(".u", s)))
        ))
      }
    ),
    merge = list(rlang::call2(
      "sas_rt_merge_next",
      rlang::sym(rd_name(".m", s)),
      quote(pdv),
      !!!if (!is.null(s$end)) list(end = s$end)
    )),
    output = {
      targets <- if (length(s$targets) == 0) {
        integer()
      } else {
        k <- match(s$targets, vapply(an$dsir$slots$outputs, `[[`, "", "name"))
        if (anyNA(k)) {
          abort_syntax(
            paste0(
              "OUTPUT to ",
              toupper(s$targets[is.na(k)][1]),
              " which is not on the DATA statement"
            ),
            s$line
          )
        }
        k
      }
      output_langs(targets)
    },
    put = sink_append_langs(
      cx$sink,
      if (length(s$items) == 1L && identical(s$items[[1]]$kind, "all")) {
        rlang::call2("sas_rt_put_all", quote(pdv), quote(.st))
      } else {
        put_line_lang(s, cx)
      }
    ),
    call = if (s$routine %in% c("missing", "sortn", "sortc")) {
      gen_row_call_vars(s, cx)
    } else if (s$routine == "symdel") {
      args <- lapply(s$args, g)
      list(cg_call(
        "sas_rt_symdel",
        c(
          list(rlang::sym(".symtab"), args[[1]], .line = as.integer(s$line)),
          if (length(args) >= 2L) list(option = args[[2]])
        )
      ))
    } else if (s$routine == "execute") {
      # the %PUT lines of its macro code go to the log between the PUT lines
      list(assign_lang(
        rlang::sym(".log"),
        rlang::call2(
          "c",
          rlang::sym(".log"),
          cg_call(
            "sas_rt_call_execute",
            list(rlang::sym(".symtab"), g(s$args[[1]]), .line = as.integer(s$line))
          )
        )
      ))
    } else {
      args <- lapply(s$args, g)
      list(cg_call(
        "sas_rt_symput",
        c(
          list(rlang::sym(".symtab"), args[[1]], args[[2]], trim = s$routine == "symputx"),
          if (length(args) >= 3) list(scope = args[[3]]),
          .line = as.integer(s$line)
        )
      ))
    },
    list()
  )
}

output_langs <- function(ks) {
  list(rlang::call2(
    "sas_rt_write_pdv",
    rlang::sym(".st"),
    rlang::sym("pdv"),
    !!!if (length(ks)) list(cg_val(as.integer(ks)))
  ))
}

# CALL MISSING / SORTN / SORTC on variables and array elements.
gen_row_call_vars <- function(s, cx) {
  an <- cx$an
  refs <- lapply(s$targets, function(t) {
    if (t$node == "var") var_lang(t$name, cx) else gen_array_lang(t, cx)
  })
  if (s$routine == "missing") {
    return(Map(
      function(ref, t) {
        ty <- expr_type(t, an)
        assign_lang(ref, if (ty$type == "char") char_const_lang("", ty$len) else NA_real_)
      },
      refs,
      s$targets
    ))
  }
  # a row-by-row (L3) step: the cells of the row through call_sort_cells() (the
  # core of sas_call_sortn() / sas_call_sortc()); no tibble per row
  kind <- if (s$routine == "sortn") "n" else "c"
  cx$n_tmp <- cx$n_tmp + 1L
  tmp <- rlang::sym(paste0(".srt", cx$n_tmp))
  sorted <- rlang::call2(
    "call_sort_cells",
    rlang::call2("c", !!!refs),
    rlang::call2("rep", 1L, as.integer(length(refs))),
    kind
  )
  c(
    list(assign_lang(tmp, sorted)),
    Map(
      function(ref, k) assign_lang(ref, rlang::call2("[[", tmp, k)),
      refs,
      seq_along(refs)
    )
  )
}

# Whether an iterative DO can run as a for loop over sas_do_seq(): the body
# must not assign the index variable (directly, through an array element,
# CALL, INPUT or a reading statement), leave the loop early, or combine
# WHILE/UNTIL with TO.  Otherwise the while form with sas_rt_do_test() stays.
loop_seq_ok <- function(s, an) {
  if (!identical(s$kind, "iter") || is.null(s$to) || !is.null(s$while_until)) {
    return(FALSE)
  }
  v <- s$var
  if (any(vapply(an$arrays, function(a) !isTRUE(a$temporary) && v %in% a$elems, NA))) {
    return(FALSE)
  }
  unsafe <- function(x) {
    st <- x$stmt
    if (!is.character(st) || length(st) != 1L) {
      return(FALSE)
    }
    if (
      st %in%
        c(
          "leave",
          "goto",
          "link",
          "return",
          "stop",
          "delete",
          "abort",
          "endsas",
          "endrsubmit",
          "method",
          "subset_if",
          "call",
          "input"
        )
    ) {
      return(TRUE)
    }
    if (st %in% c("set", "merge", "update")) {
      ds <- x$datasets
      if (!is.list(ds) || !length(ds)) {
        return(TRUE)
      }
      outs <- lapply(ds, `[[`, "out_names")
      if (any(vapply(outs, is.null, NA))) {
        return(TRUE)
      }
      return(v %in% unlist(outs, use.names = FALSE))
    }
    if (st %in% c("assign", "sum")) {
      t <- x$target
      return(is.list(t) && identical(t$node, "var") && identical(t$name, v))
    }
    if (st == "substr_assign") {
      return(identical(x$var, v))
    }
    if (st == "do") {
      if (identical(x$kind, "over")) {
        return(TRUE)
      }
      return(identical(x$var, v))
    }
    FALSE
  }
  if (stmt_any(s$body, unsafe)) {
    return(FALSE)
  }
  # a method expression (for example `rc = h.find();`) writes the object's
  # data variables into the PDV, the index variable among them possibly
  has_method <- new.env(parent = emptyenv())
  has_method$value <- FALSE
  array_walk_lists(s$body, function(x) {
    if (identical(x[["node"]], "method")) {
      has_method$value <- TRUE
    }
  })
  !isTRUE(has_method$value)
}

gen_row_do <- function(s, cx) {
  g <- function(e) gen_lang(e, cx)
  body <- gen_row_block(s$body, cx)
  if (s$kind == "block") {
    return(body)
  }
  cx$n_tmp <- cx$n_tmp + 1L
  k <- cx$n_tmp
  tmp <- function(stem) rlang::sym(paste0(".", stem, k))
  brk_unless <- function(cond) rlang::call2("if", rlang::call2("!", cond), quote(break))
  if (s$kind == "while") {
    return(list(rlang::call2(
      "repeat",
      brace(c(list(brk_unless(rlang::call2("sas_true", g(s$cond)))), body))
    )))
  }
  plain <- !loop_ctl(s, "continue")
  if (s$kind == "until" && plain) {
    # the body, then the test (CONTINUE would skip the test: the form below)
    return(list(rlang::call2(
      "repeat",
      brace(c(body, list(rlang::call2("if", rlang::call2("sas_true", g(s$cond)), quote(break)))))
    )))
  }
  if (s$kind == "until") {
    return(list(
      assign_lang(tmp("first"), TRUE),
      rlang::call2(
        "repeat",
        brace(c(
          list(
            rlang::call2(
              "if",
              rlang::call2(
                "&&",
                rlang::call2("!", tmp("first")),
                rlang::call2("sas_true", g(s$cond))
              ),
              quote(break)
            ),
            assign_lang(tmp("first"), FALSE)
          ),
          body
        ))
      )
    ))
  }
  ref <- var_lang(s$var, cx)
  if (s$kind == "list") {
    return(list(rlang::call2(
      "for",
      tmp("v"),
      cg_call("list", lapply(s$values, g)),
      brace(c(list(assign_lang(ref, coerce_var_lang(tmp("v"), s$var, cx))), body))
    )))
  }
  wu <- s$while_until
  const <- function(e) !is.null(e) && identical(e$node, "num")
  if (loop_seq_ok(s, cx$an)) {
    seq <- tmp("seq")
    v <- tmp("v")
    in_body <- brace(c(list(assign_lang(ref, v)), body))
    if (const(s$from) && const(s$to) && (is.null(s$by) || const(s$by))) {
      from_lang <- g(s$from)
      to_lang <- g(s$to)
      by_lang <- if (is.null(s$by)) 1 else g(s$by)
      return(list(
        assign_lang(ref, from_lang),
        assign_lang(seq, rlang::call2("sas_do_seq", from_lang, to_lang, by_lang)),
        rlang::call2("for", v, seq, in_body),
        assign_lang(ref, rlang::call2("attr", seq, "after"))
      ))
    }
    return(list(
      assign_lang(tmp("from"), g(s$from)),
      assign_lang(tmp("to"), g(s$to)),
      assign_lang(tmp("by"), if (is.null(s$by)) 1 else g(s$by)),
      assign_lang(ref, tmp("from")),
      assign_lang(seq, rlang::call2("sas_do_seq", tmp("from"), tmp("to"), tmp("by"))),
      rlang::call2("for", v, seq, in_body),
      assign_lang(ref, rlang::call2("attr", seq, "after"))
    ))
  }
  if (plain && is.null(wu) && const(s$from) && const(s$to) && (is.null(s$by) || const(s$by))) {
    # constant bounds: the index, the test, the body, the step
    by <- if (is.null(s$by)) 1 else g(s$by)
    return(list(
      assign_lang(ref, g(s$from)),
      rlang::call2(
        "while",
        rlang::call2("sas_rt_do_test", ref, g(s$to), by),
        brace(c(body, list(assign_lang(ref, rlang::expr(!!ref + !!by)))))
      )
    ))
  }
  # the start, TO and BY are evaluated before the index is assigned
  list(
    assign_lang(tmp("from"), g(s$from)),
    assign_lang(tmp("to"), g(s$to)),
    assign_lang(tmp("by"), if (is.null(s$by)) 1 else g(s$by)),
    assign_lang(ref, tmp("from")),
    assign_lang(tmp("first"), TRUE),
    rlang::call2(
      "repeat",
      brace(c(
        list(rlang::call2(
          "if",
          rlang::call2("!", tmp("first")),
          brace(c(
            if (identical(wu$kind, "until")) {
              list(rlang::call2("if", rlang::call2("sas_true", g(wu$cond)), quote(break)))
            },
            list(assign_lang(ref, rlang::expr(!!ref + !!tmp("by"))))
          ))
        )),
        list(
          assign_lang(tmp("first"), FALSE),
          brk_unless(rlang::call2("sas_rt_do_test", ref, tmp("to"), tmp("by")))
        ),
        if (identical(wu$kind, "while")) list(brk_unless(rlang::call2("sas_true", g(wu$cond)))),
        body
      ))
    )
  )
}

# Does the body of DO loop `s` hold statement `what` (LEAVE, CONTINUE) that
# acts on this loop (outside nested DO loops)?
loop_ctl <- function(s, what) {
  has <- function(x) {
    if (is.null(x)) {
      return(FALSE)
    }
    if (x$stmt == what) {
      return(TRUE)
    }
    if (x$stmt == "do" && x$kind != "block") {
      return(FALSE)
    }
    any(vapply(stmt_children(x), has, NA))
  }
  any(vapply(s$body, has, NA))
}

gen_row_select <- function(s, cx) {
  pre <- list()
  sel <- NULL
  if (!is.null(s$expr)) {
    cx$n_tmp <- cx$n_tmp + 1L
    sel <- paste0(".s", cx$n_tmp)
    pre <- list(assign_lang(rlang::sym(sel), gen_lang(s$expr, cx)))
  }
  other <- if (s$has_otherwise) {
    gen_row_stmt(s$otherwise, cx)
  } else {
    list(rlang::call2(
      "sas_rt_select_error",
      .at = rlang::call2(
        "c",
        as.integer(s$end_line %||% s$line),
        as.integer(s$end_col %||% NA_integer_)
      )
    ))
  }
  # the WHEN chain from the last clause up: `if (c1) {..} else if (c2) {..} else {..}`
  conds <- lapply(s$whens, when_cond_lang, sel = if (!is.null(sel)) rlang::sym(sel), cx = cx)
  bodies <- lapply(s$whens, function(w) brace(gen_row_stmt(w$body, cx)))
  chain <- if (length(s$whens) == 0) {
    other
  } else {
    acc <- if (length(other)) brace(other)
    for (k in rev(seq_along(s$whens))) {
      acc <- if (is.null(acc)) {
        rlang::call2("if", conds[[k]], bodies[[k]])
      } else {
        rlang::call2("if", conds[[k]], bodies[[k]], acc)
      }
    }
    list(acc)
  }
  out <- c(pre, chain)
  # LEAVE leaves the SELECT group: the SELECT runs inside a one-pass loop
  # whose `break` is the LEAVE
  if (!select_ctl(s, "leave")) {
    return(out)
  }
  if (select_ctl(s, "continue", nested = TRUE)) {
    abort_unsupported("CONTINUE inside a SELECT group that holds a LEAVE", s$line)
  }
  list(rlang::call2("repeat", brace(c(out, list(quote(break))))))
}

# Does a WHEN or OTHERWISE body of SELECT `s` hold statement `what` that acts
# on this SELECT (outside an iterative DO loop; also inside nested SELECT
# groups when `nested`)?
select_ctl <- function(s, what, nested = FALSE) {
  has <- function(x) {
    if (is.null(x)) {
      return(FALSE)
    }
    if (x$stmt == what) {
      return(TRUE)
    }
    if (x$stmt == "do" && x$kind != "block") {
      return(FALSE)
    }
    if (x$stmt == "select" && !nested) {
      return(FALSE)
    }
    any(vapply(stmt_children(x), has, NA))
  }
  any(vapply(stmt_children(s), has, NA))
}

# Translation driver ------------------------------------------------------

# (its reads: cg_reads_collect(), ds_options.R)
translate_step <- function(step, meta, level = "auto") {
  cg_reads_collect(translate_step_code(step, meta, level))
}

partial_ranges <- function(stmts) {
  parts <- lapply(stmts, function(s) {
    list(
      if (identical(s$stmt, "array")) {
        Filter(function(it) identical(it$kind, "range"), s$items)
      } else {
        NULL
      },
      if (!is.null(s$body)) partial_ranges(s$body) else NULL,
      if (!is.null(s$then)) partial_ranges(list(s$then)) else NULL,
      if (!is.null(s[["else"]])) partial_ranges(list(s[["else"]])) else NULL
    )
  })
  unlist(
    Filter(Negate(is.null), unlist(parts, recursive = FALSE)),
    recursive = FALSE,
    use.names = FALSE
  )
}

partial_range_names <- function(from, to, rule) {
  from <- tolower(from)
  to <- tolower(to)
  prefix <- tolower(rule$prefix %||% "")
  suffix <- tolower(rule$suffix %||% "")
  if (
    !startsWith(from, prefix) ||
      !startsWith(to, prefix) ||
      !endsWith(from, suffix) ||
      !endsWith(to, suffix)
  ) {
    return(NULL)
  }
  a <- substring(from, nchar(prefix) + 1L, nchar(from) - nchar(suffix))
  b <- substring(to, nchar(prefix) + 1L, nchar(to) - nchar(suffix))
  if (!grepl("^[0-9]+$", a) || !grepl("^[0-9]+$", b)) {
    return(NULL)
  }
  n <- as.integer(a):as.integer(b)
  paste0(prefix, n, suffix)
}

# A DATA step that reads a partial layout and only names dynamic columns
# (COL1-COL4): materialise those columns for the analysis, so the reduction is
# the same as with a complete layout.  The runtime .expect_cols guard checks
# that the columns really exist before the step runs.
partial_step_meta <- function(step, meta) {
  out <- list(meta = meta, expect = character(), data = character())
  if (!identical(step$type, "data")) {
    return(out)
  }
  ranges <- partial_ranges(step$stmts)
  out_names <- unlist(
    lapply(step$outputs, function(o) {
      opts <- o$options
      c(
        if (!is.null(opts$keep)) resolve_ds_items(opts$keep, character(), step$line) else NULL,
        if (!is.null(opts$rename)) names(opts$rename) else NULL,
        if (!is.null(opts$drop)) resolve_ds_items(opts$drop, character(), step$line) else NULL
      )
    }),
    use.names = FALSE
  )
  if (!length(ranges) && !length(out_names)) {
    return(out)
  }
  readers <- Filter(function(s) s$stmt %in% c("set", "merge"), step$stmts)
  ds <- unique(unlist(
    lapply(readers, function(s) {
      vapply(s$datasets, `[[`, "", "name")
    }),
    use.names = FALSE
  ))
  expect_parts <- vector("list", length(ds))
  data_parts <- vector("list", length(ds))
  n_part <- 0L
  for (nm in ds) {
    m <- meta[[nm]]
    l <- if (inherits(m, "sas_meta_partial")) {
      layout_partial(segments = m$segments, reason = m$reason)
    } else if (descriptor_known(m)) {
      attr(m, "sasonr_meta_extra", exact = TRUE)$partial_layout
    } else {
      m$partial_layout
    }
    if (is.null(l)) {
      next
    }
    rules <- Filter(
      Negate(is.null),
      lapply(l@segments, function(s) {
        if (identical(s$kind, "dynamic")) s$rule else NULL
      })
    )
    exp <- unique(c(
      unlist(
        lapply(ranges, function(r) {
          unlist(lapply(rules, function(rule) partial_range_names(r$from, r$to, rule)))
        }),
        use.names = FALSE
      ),
      out_names
    ))
    if (!length(exp)) {
      next
    }
    u <- an_partial_uses(exp, l)
    if (!u$ok) {
      next
    }
    meta[[nm]] <- layout_partial_materialize(l, u$expect)
    n_part <- n_part + 1L
    expect_parts[[n_part]] <- u$expect
    data_parts[[n_part]] <- nm
  }
  out$meta <- meta
  out$expect <- unique(unlist(expect_parts[seq_len(n_part)], use.names = FALSE))
  out$data <- unique(unlist(data_parts[seq_len(n_part)], use.names = FALSE))
  out
}

# The BY specification the step runner uses to check the read order before the
# generated body runs.  The names are the data sets of the SET/MERGE statement
# the BY belongs to; other reads of the step (a hash table, for example) are
# not checked.
step_by_spec <- function(an) {
  by <- an$dsir$slots$by
  if (is.null(by)) {
    return(NULL)
  }
  srcs <- Filter(function(s) !is.null(s$stmt$by_spec), an$dsir$slots$source)
  if (length(srcs)) {
    reads <- unique(unlist(
      lapply(srcs, function(s) vapply(s$datasets, `[[`, "", "name")),
      use.names = FALSE
    ))
    if (length(reads)) by$reads <- tolower(reads)
  }
  if (length(by$vars) && !is.null(an$info)) {
    by$lens <- vapply(
      by$vars,
      function(v) {
        inf <- an$info[[v]]
        if (is.null(inf)) {
          return(NA_integer_)
        }
        if (identical(inf$type, "char")) {
          as.integer(inf$len %||% NA_integer_)
        } else {
          as.integer(an$numlen[[v]] %||% 8L)
        }
      },
      1L
    )
  }
  by
}

translate_step_code <- function(step, meta, level = "auto") {
  ct_reset()
  pm <- partial_step_meta(step, meta)
  meta <- pm$meta
  an <- sas_analyze(step, meta, level)
  title <- if (step$null) {
    "_NULL_"
  } else {
    paste(toupper(vapply(step$outputs, `[[`, "", "name")), collapse = " ")
  }
  header <- c(
    sprintf("# ---- DATA %s (SAS line %d) -- level %s", title, as.integer(step$line), an$level),
    paste0("# ", an$level, ": ", paste(an$reasons, collapse = "; "))
  )
  body <- if (an$level == "L3") gen_row_step(an) else gen_vec_step(an)
  stmt_code <- attr(body, "stmt_code") %||% attr(body, "cx")$stmt_code
  attr(body, "stmt_code") <- NULL
  # the declared-input form of a vectorised step (codegen_form.R), or why not
  form <- if (an$level == "L3") {
    list(why = "a row-by-row (L3) step")
  } else {
    ds_form_translate(an, step, attr(body, "cx"), header)
  }
  attr(body, "cx") <- NULL
  if (!is.null(an$file)) {
    # FILE PRINT: the lines go to the step's listing, in pages
    write <- if (identical(an$file$kind, "print")) {
      rlang::call2(
        "<-",
        quote(.lst),
        rlang::call2(
          "sas_rt_print_file",
          quote(.fput),
          quote(.titles),
          quote(.settings),
          quote(sas_rt_print_n)
        )
      )
    } else {
      rlang::call2("sas_rt_file_write", an$file$path, quote(.fput), mod = isTRUE(an$file$mod))
    }
    body <- c(list(cgi(quote(.fput <- character()))), body, list(cgi(write)))
  }
  # the normalised display of each element; the code that runs is built
  # from it (cgi_run()), so it is normalised once
  disp <- lapply(body, cgi_disp)
  uninit <- uninit_vars(an)
  notes <- c(
    compile_notes(),
    if (length(uninit) > 0) {
      sprintf(
        "NOTE: Variable %s is uninitialized.",
        vapply(uninit, function(v) an$info[[v]]$disp %||% v, "")
      )
    }
  )
  list(
    # `exprs`: the language objects that run; `code`, their display, and
    # `items`, the text of each item, are added by step_lay_out() when the
    # step leaves the engine (sas_script() lays the step out again for the
    # column of its body)
    exprs = lapply(disp, cg_lang),
    # the structures the display is rendered from (the tidy form of
    # sas_script()) and the comment lines above them
    disp = disp,
    header = header,
    level = an$level,
    reasons = an$reasons,
    line = step$line,
    # the BY variables of the SET (the engine checks their order before the
    # step's code runs; the code itself does not call sas_rt_check_sorted())
    by = step_by_spec(an),
    # (a hash object's OUTPUT data set is written when the method runs: its
    # NOTE comes before those of the step's output data sets)
    outputs = c(names(an$hash_outputs), vapply(an$dsir$slots$outputs, `[[`, "", "name")),
    meta = out_meta(an),
    compile_notes = notes,
    dsform = form$form,
    dsform_why = form$why,
    expect_cols = pm$expect,
    expect_data = pm$data,
    # the code and SAS line of each statement (cx_note_stmt())
    stmt_code = stmt_code
  )
}

# Names that exist only in generated step code: the rlang::expr() templates
# above mention them, and R CMD check would read them as undefined globals.
utils::globalVariables(c(".inf", ".m_in", ".st", ".status", "pdv", "work"))
