# Compile-time analysis of a DATA step AST.
#
# Builds the PDV (variables in compile order with type/length/retain status),
# resolves OF lists and array declarations, validates functions and formats,
# and decides the compilation level (plan.md section 2.2):
#   L1  pure vectorisable: assignments, IF/ELSE, SELECT, WHERE, KEEP/DROP...
#   L2  recognised cross-row patterns: BY + FIRST./LAST., sum statements
#       (optionally reset at FIRST.x), unconditional LAG/DIF, END=,
#       `if last.x then output;`
#   L3  anything else: explicit row-by-row PDV loop.

# lag, lag2, dif3 ... -> list(kind, n) or NULL
lag_kind <- function(name) {
  sp <- split_trailing_digits(name)
  if (!sp$base %in% c("lag", "dif")) {
    return(NULL)
  }
  list(kind = sp$base, n = if (is.na(sp$width)) 1L else sp$width)
}

# Analysis state ----------------------------------------------------------

new_state <- function(meta) {
  st <- new.env(parent = emptyenv())
  st$order <- character()
  st$info <- list()
  st$arrays <- list()
  st$formats <- list()
  st$labels <- character()
  st$readers <- list()
  # component objects by name (DECLARE): their class ("hash"); what is known
  # of them (an_hash_method()); the data sets of their OUTPUT calls
  st$objects <- list()
  st$obj_def <- list()
  st$hash_outputs <- list()
  st$by <- NULL
  st$meta <- meta
  st$lag_sites <- 0L
  st$loop_depth <- 0L
  st$datalines <- NULL
  st$uses <- character()
  st$retain_stmt_vars <- character()
  st$retain_only <- character()
  st$infile <- NULL
  st$informats <- list()
  st$numlen <- list()
  st$dl <- NULL
  # context of function calls for the feature registry (registry.R): "data",
  # "where" (an_where()), "sql" (sql_expr.R)
  st$context <- "data"
  # what the compiled walk knows of the functions (an_fn_facts())
  .an_cache$facts <- new.env(parent = emptyenv())
  st
}

# A WHERE expression (WHERE statement, WHERE= option, WHERE of a PROC):
# functions in it are checked against the registry in the "where" context.
an_where <- function(e, st) {
  old <- st$context
  st$context <- "where"
  on.exit(st$context <- old)
  an_expr(e, st)
}

# The variables of a DATA step being analysed: a hashed environment while the
# statements are annotated (a named list would be searched and copied for every
# new variable), the named list in the order of `st$order` afterwards. Other
# analysis states (PROC steps) keep a named list; reg_var() takes both.
info_store <- function() new.env(parent = emptyenv())

info_as_list <- function(info, order) {
  if (!is.environment(info)) {
    return(info)
  }
  keys <- order[!duplicated(order)]
  extra <- setdiff(sort(ls(info, all.names = TRUE)), keys)
  out <- mget(c(keys, extra), envir = info, inherits = FALSE, ifnotfound = list(NULL))
  out[!vapply(out, is.null, NA)]
}

reg_var <- function(
  st,
  name,
  type = NA_character_,
  len = NA_integer_,
  kind = "data",
  disp = name,
  retained = FALSE,
  init = NULL
) {
  inf <- st$info[[name]]
  if (is.null(inf)) {
    # taken out of the state first: changed in place, not copied per variable
    order <- st$order
    st$order <- NULL
    order[length(order) + 1L] <- name
    st$order <- order
    inf <- list(type = type, len = len, kind = kind, disp = disp, retained = retained, init = init)
  } else {
    inf$label_only <- NULL
    if (is.na(inf$type) && !is.na(type)) {
      inf$type <- type
      inf$len <- len
    }
    if (retained) {
      inf$retained <- TRUE
    }
    if (!is.null(init)) inf$init <- init
  }
  info <- st$info
  st$info <- NULL
  info[[name]] <- inf
  st$info <- info
  invisible(inf)
}

var_type <- function(st, name) {
  inf <- st$info[[name]]
  if (is.null(inf) || is.na(inf$type)) "num" else inf$type
}

# Resolve variable-list items (names, ranges, prefixes, arrays) to names.
resolve_items <- function(items, st, line = NULL, register = TRUE) {
  out <- character()
  disp <- character()
  for (it in items) {
    names <- switch(
      it$kind,
      name = {
        if (!is.null(it$text)) {
          disp[it$name] <- it$text
        }
        it$name
      },
      range = {
        nms <- expand_numbered_range(it$from, it$to, line)
        if (!is.null(it$text)) {
          # the stored name keeps the spelling of the first name of the range
          base <- split_trailing_digits(it$text)$base
          disp[nms] <- paste0(base, substring(nms, nchar(base) + 1L))
        }
        nms
      },
      pos_range = {
        a <- match(it$from, st$order)
        b <- match(it$to, st$order)
        if (is.na(a) || is.na(b) || a > b) {
          abort_syntax(paste0("invalid variable range ", it$from, "--", it$to), line)
        }
        st$order[a:b]
      },
      prefix = st$order[
        startsWith(st$order, it$prefix) &
          vapply(st$order, function(v) st$info[[v]]$kind == "data", logical(1))
      ],
      array = {
        arr <- st$arrays[[it$name]]
        if (is.null(arr)) {
          abort_syntax(paste0("'", it$name, "' is not an array"), line)
        }
        if (arr$temporary) {
          abort_unsupported("temporary arrays in variable lists", line)
        }
        arr$elems
      },
      special = {
        data_vars <- st$order[vapply(st$order, function(v) st$info[[v]]$kind == "data", logical(1))]
        switch(
          it$name,
          "_all_" = data_vars,
          "_numeric_" = data_vars[vapply(
            data_vars,
            function(v) var_type(st, v) == "num",
            logical(1)
          )],
          "_character_" = data_vars[vapply(
            data_vars,
            function(v) var_type(st, v) == "char",
            logical(1)
          )]
        )
      }
    )
    out <- c(out, names)
  }
  if (register) {
    for (v in out) {
      if (is.null(st$info[[v]])) reg_var(st, v, disp = disp[v] %|NA|% v)
    }
  }
  attr(out, "disp") <- disp
  out
}

# Expression typing -------------------------------------------------------

# The working length of a character expression (the length of the result a
# function returns before it is stored), as opposed to the length a new
# variable gets (expr_type()), for `use` "lengthm" (LENGTHM) or "put" (PUT
# with a format's default width): "max" for a result of 32767 bytes (REPEAT,
# CATS, CATX, TRANWRD; QUOTE for LENGTHM; UPCASE of REPEAT; for LENGTHM a
# REPEAT followed by a quoted string), "unknown" where the working length is
# not known (other functions with a default length of 200, any other use of
# such a result), "plain" otherwise (the length of expr_type()).
chr_buf_kind <- function(e, use = c("lengthm", "put")) {
  use <- match.arg(use)
  if (!is.list(e) || is.null(e$node)) {
    return("plain")
  }
  is_call <- function(x, nm) identical(x$node, "call") && x$name %in% nm
  if (identical(e$node, "binary") && identical(e$op, "||")) {
    if (use == "lengthm" && is_call(e$lhs, "repeat") && identical(e$rhs$node, "str")) {
      return("max")
    }
    k <- c(chr_buf_kind(e$lhs, use), chr_buf_kind(e$rhs, use))
    return(if (all(k == "plain")) "plain" else "unknown")
  }
  if (!identical(e$node, "call")) {
    return("plain")
  }
  max_fns <- c("repeat", "cats", "catx", "tranwrd", if (use == "lengthm") "quote")
  if (e$name %in% max_fns) {
    return("max")
  }
  if (e$name == "upcase" && length(e$args) == 1L && is_call(e$args[[1]], "repeat")) {
    return("max")
  }
  k <- vapply(e$args, chr_buf_kind, "", use = use)
  if (any(k != "plain")) {
    return("unknown")
  }
  spec <- fn_table[[e$name]]
  if (!is.null(spec) && identical(spec$type, "char") && is.numeric(spec$len) && spec$len >= 200) {
    return("unknown")
  }
  "plain"
}

expr_type <- function(e, st) {
  num <- list(type = "num", len = 8L)
  if (!is.null(e$sql_type)) {
    return(e$sql_type)
  }
  switch(
    e$node,
    num = ,
    missing = ,
    method = ,
    obj_attr = num,
    str = list(type = "char", len = max(1L, chr_bytes(e$value))),
    var = {
      inf <- st$info[[e$name]]
      if (!is.null(inf) && identical(inf$type, "char")) list(type = "char", len = inf$len) else num
    },
    array_ref = {
      arr <- st$arrays[[e$name]]
      if (arr$type == "char") list(type = "char", len = arr$len) else num
    },
    binary = {
      if (e$op == "||") {
        list(type = "char", len = concat_len(e, st))
      } else {
        num
      }
    },
    call = {
      lk <- lag_kind(e$name)
      if (!is.null(lk)) {
        if (lk$kind == "dif") {
          return(num)
        }
        return(expr_type(e$args[[1]], st))
      }
      if (e$name == "put") {
        a <- expr_type(e$args[[1]], st)
        w <- fmt_width(e$fmt, a$type == "char")
        if (is.na(w)) {
          w <- if (a$type == "char") {
            (e$put_default_w %||% a$len) + if (identical(e$fmt$name, "quote")) 2L else 0L
          } else {
            12L
          }
        }
        return(list(type = "char", len = vctrs::vec_cast(w, integer())))
      }
      if (e$name == "input") {
        uf <- user_fmt(e$fmt$name, e$fmt$char, "invalue")
        if (e$fmt$char || isTRUE(uf$char)) {
          w <- if (!is.null(uf) && is.na(e$fmt$w)) uf$default_w else e$fmt$w
          if (is.na(w) && is.null(uf)) {
            w <- registry_defw("informat", e$fmt)
          }
          if (is.na(w)) {
            a <- expr_type(e$args[[1]], st)
            w <- if (a$type == "char") a$len else 12L
          }
          # $HEXw. yields w/2 bytes, every other character informat keeps w
          len <- if (identical(e$fmt$name, "hex")) {
            vctrs::vec_cast(w %/% 2L, integer())
          } else {
            vctrs::vec_cast(w, integer())
          }
          return(list(type = "char", len = len))
        }
        return(num)
      }
      spec <- fn_table[[e$name]]
      if (is.null(spec) || spec$type == "num") {
        return(num)
      }
      if (identical(spec$len, "arg")) {
        a <- expr_type(e$args[[1]], st)
        # SUBSTRN of a number: length 8; others: the BEST12. text
        return(list(
          type = "char",
          len = if (a$type == "char") {
            a$len
          } else if (e$name == "substrn") {
            8L
          } else {
            12L
          }
        ))
      }
      list(type = "char", len = spec$len)
    },
    num
  )
}

# Expression annotation ---------------------------------------------------

# The length of a concatenation `e` (a || b): the sum over its operands that
# are not concatenations themselves (character: their length, numbers: 12),
# on an explicit stack (long chains of ||).
concat_len <- function(e, st) {
  len <- 0L
  stack <- list(e$rhs, e$lhs)
  top <- 2L
  while (top > 0L) {
    x <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (identical(x$node, "binary") && identical(x$op, "||") && is.null(x$sql_type)) {
      if (top + 2L > length(stack)) {
        length(stack) <- 2L * (top + 2L)
      }
      stack[top + 1L] <- list(x$rhs)
      stack[top + 2L] <- list(x$lhs)
      top <- top + 2L
      next
    }
    a <- expr_type(x, st)
    len <- len + if (a$type == "char") a$len else 12L
  }
  len
}

# Annotates an expression tree (types, conversions, variable registration).
# The walk is compiled (src/analyze.cpp): it handles the operators, constants,
# plain variable references and calls of ordinary functions itself and calls
# the R functions below for everything that may write to the log, raise a
# condition or rewrite a node: an_expr_step() for the other nodes, an_call(),
# an_binary_done(), an_compare_done(), an_match_done(), convert_fn_args().
an_expr <- function(e, st) an_expr_cpp(e, st, .an_cache$facts)

# What the compiled walk knows of the functions of the step being analysed
# (an_fn_facts()), reset with every analysis state.
.an_cache <- new.env(parent = emptyenv())
.an_cache$facts <- new.env(parent = emptyenv())

# The nodes the compiled walk leaves to R: method calls and attributes of
# component objects, automatic variables, FIRST./LAST. flags, a variable of a
# state whose variables are a list, a reference to an array that is not
# declared or has the wrong number of subscripts, an OF list outside a call.
# Returns the node, or ast_open() (its children, then `done`).
an_expr_step <- function(e, st) {
  switch(
    e$node,
    method = ,
    obj_attr = {
      if (is.null(st$objects[[e$obj]])) {
        abort_unsupported(
          paste0(toupper(e$obj), " is not an object declared before this reference"),
          e$line
        )
      }
      if (e$node == "obj_attr" && (e$attr != "num_items" || st$objects[[e$obj]] != "hash")) {
        abort_unsupported(paste0("the attribute ", toupper(e$attr)), e$line)
      }
      if (
        e$node == "method" &&
          st$objects[[e$obj]] == "hiter" &&
          !e$method %in% c("first", "last", "next", "prev")
      ) {
        abort_unsupported(paste0("the hash iterator method ", toupper(e$method)), e$line)
      }
      if (e$node == "method") {
        # a variable named only in method arguments gets no uninitialized
        # NOTE
        for (k in seq_along(e$args)) {
          st$method_arg_vars <- c(st$method_arg_vars, expr_var_names(e$args[[k]]$value))
        }
        return(ast_open(lapply(e$args, `[[`, "value"), function(v) {
          for (k in seq_along(e$args)) {
            e$args[[k]] <- ast_set(e$args[[k]], "value", v[[k]])
          }
          an_hash_method(e, st)
          e
        }))
      }
    },
    var = {
      if (e$name %in% c("_infile_", "_cmd_", "_msg_", "_iorc_")) {
        abort_unsupported(paste0("automatic variable ", toupper(e$name)), e$line)
      }
      if (e$name %in% c("_n_", "_error_")) {
        reg_var(st, e$name, "num", kind = "auto", disp = toupper(e$name))
      } else if (startsWith(e$name, "first.") || startsWith(e$name, "last.")) {
        # a flag used before its SET or MERGE statement (DO UNTIL (LAST.x) of the DOW pattern)
        if (is.null(st$info[[e$name]]) && sub("^[^.]*[.]", "", e$name) %in% st$by$vars) {
          register_by_flags(st)
        }
        if (is.null(st$info[[e$name]])) {
          abort_unsupported(
            paste0(
              toupper(e$name),
              " without a BY statement for a SET or MERGE statement before it"
            ),
            e$line
          )
        }
      } else if (is.null(st$info[[e$name]])) {
        reg_var(st, e$name, disp = e$text %||% e$name)
      }
      st$uses <- c(st$uses, e$name)
    },
    array_ref = {
      arr <- st$arrays[[e$name]]
      if (is.null(arr)) {
        abort_syntax(paste0("'", e$name, "' is not an array"), e$line)
      }
      n_dim <- max(1L, length(arr$dims))
      if (length(e$index) != n_dim) {
        abort_unsupported(
          paste0(
            "a reference to array ",
            toupper(e$name),
            " with ",
            length(e$index),
            " subscripts for ",
            n_dim,
            " dimensions"
          ),
          e$line
        )
      }
      return(ast_open(e$index, function(v) {
        names(v) <- names(e$index)
        e["index"] <- list(v)
        e
      }))
    },
    of = abort_syntax("OF variable list outside a function call", e$line)
  )
  e
}

# What the compiled walk needs to know of function `name` in a DATA step,
# computed once per name and analysis state (stored in `facts`): `fast`, a
# call it may complete itself (an ordinary function, not gated by the feature
# registry in the DATA step: an_call() would do nothing but annotate its
# arguments and convert them, given an accepted number of arguments);
# `lag` ("lag", "dif" or ""), `ret` (the type of its result, "num", "char" or
# "?" when only expr_type() knows); the accepted numbers of arguments of the
# registry (`has_sas_n`, `smin`, `smax`) and of the implementation (`fmin`,
# `fmax`); the argument types for convert_fn_args() (`fixed`: fn_arg_types,
# `rtypes`: the registry's list before it is repeated to the number of
# arguments); `arg_len`, a character result as long as the first argument.
# Anything unexpected (a warning, an error) makes `ok` FALSE: R
# does all of it, call by call.
an_fn_facts <- function(name, facts) {
  bad <- FALSE
  out <- withCallingHandlers(
    tryCatch(an_fn_facts_of(name), error = function(e) NULL),
    warning = function(w) {
      bad <<- TRUE
      invokeRestart("muffleWarning")
    }
  )
  if (bad || is.null(out)) {
    out <- list(
      ok = FALSE,
      fast = FALSE,
      lag = "",
      ret = "?",
      has_sas_n = FALSE,
      smin = NA_real_,
      smax = NA_real_,
      fmin = 0,
      fmax = 0,
      fixed = NULL,
      rtypes = NULL,
      arg_len = FALSE
    )
  }
  assign(name, out, envir = facts)
  out
}

an_fn_facts_of <- function(name) {
  lk <- lag_kind(name)
  spec <- fn_table[[name]]
  ret <- if (is.null(spec) || spec$type == "num") "num" else "char"
  sas_n <- registry_arg_counts(name)
  num1 <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x)
  fast <- is.null(lk) &&
    !is.null(spec) &&
    !name %in% c(construct_fns, "dim", "lbound", "hbound", "put", "input", "prxparse", "lengthm") &&
    !name %in% var_info_fns &&
    !grepl("^(dim|lbound|hbound)[0-9]+$", name) &&
    num1(spec$min) &&
    num1(spec$max) &&
    an_feature_quiet(name)
  fixed <- fn_arg_types[[name]]
  list(
    ok = TRUE,
    fast = fast,
    lag = lk$kind %||% "",
    ret = ret,
    has_sas_n = !is.null(sas_n),
    smin = as.double(sas_n[1] %||% NA_real_),
    smax = as.double(sas_n[2] %||% NA_real_),
    fmin = if (fast) as.double(spec$min) else 0,
    fmax = if (fast) as.double(spec$max) else 0,
    fixed = if (!is.null(fixed)) as.character(fixed),
    rtypes = if (is.null(fixed)) registry_arg_types_raw(name),
    arg_len = !is.null(spec) && identical(spec$len, "arg")
  )
}

# feature_check("function", name) in the DATA step does nothing (the
# function is neither gated nor outside its contexts)
an_feature_quiet <- function(name) {
  st <- feature_status("function", name)
  prec <- feature_precision("function", name)
  !feature_gated(st, prec) && "data" %in% feature_contexts(name)
}

# f(...) with the SAS line `line` given to a fail-loud condition raised
# without one (an_stmt_step_at() for a statement the compiled walk handles).
an_at <- function(line, f, ...) {
  tryCatch(f(...), sasonr_unsupported = function(e) {
    if (!has_sas_line(e)) {
      e <- cnd_at_line(e, line)
    }
    stop(e)
  })
}

# A comparison after its operands: a character operand compared with a
# numeric one is converted to a number (DATA step).
an_compare_done <- function(e, st) {
  if (expr_type(e$lhs, st)$type != expr_type(e$rhs, st)$type) {
    if (identical(st$context, "sql") && identical(e$op, "=") && !isTRUE(e$colon)) {
      abort_syntax(
        "Expression using equals (=) has components that are of different data types.",
        e$line
      )
    }
    if (!identical(st$context, "data")) {
      abort_unsupported("comparison between character and numeric values", e$line)
    }
    # the character side is converted to a number
    if (expr_type(e$lhs, st)$type == "char") {
      e$lhs <- an_convert(e$lhs, "num", st)
    } else {
      e$rhs <- an_convert(e$rhs, "num", st)
    }
  }
  e
}

# The checks and conversions of a binary operator after its operands.
an_binary_done <- function(e, st) {
  # a WHERE concatenation longer than 32767 characters is not supported
  # WHERE and PROC SQL do not convert numbers for a concatenation
  if (
    e$op == "||" &&
      st$context %in% c("where", "sql") &&
      (expr_type(e$lhs, st)$type != "char" || expr_type(e$rhs, st)$type != "char")
  ) {
    abort_syntax(
      if (identical(st$context, "sql")) {
        "Concatenation (||) requires character operands."
      } else {
        "WHERE clause operator requires character variables."
      },
      e$line
    )
  }
  if (e$op == "||" && identical(st$context, "where") && expr_type(e, st)$len > 32767L) {
    abort_unsupported(
      "a WHERE concatenation of more than 32767 characters (not supported)",
      e$line
    )
  }
  if (e$op == "||" && identical(st$context, "data")) {
    an_concat_n2c(e, st)
  }
  if (e$op %in% c("+", "-", "*", "/", "**", "min", "max", "and", "or")) {
    if (
      !identical(st$context, "data") &&
        (expr_type(e$lhs, st)$type == "char" || expr_type(e$rhs, st)$type == "char")
    ) {
      abort_unsupported("automatic character-to-numeric conversion", e$line)
    }
    if (expr_type(e$lhs, st)$type == "char") {
      e$lhs <- an_convert(e$lhs, "num", st)
    }
    if (expr_type(e$rhs, st)$type == "char") e$rhs <- an_convert(e$rhs, "num", st)
  }
  e
}

# CONTAINS and LIKE after their operands: character operands only; LIKE
# becomes a call of SQLLIKE.
an_match_done <- function(e, st) {
  # LIKE and CONTAINS compare character operands only
  if (expr_type(e$lhs, st)$type != "char" || expr_type(e$rhs, st)$type != "char") {
    abort_syntax(
      if (identical(st$context, "sql")) {
        paste0(toupper(e$node), " operator requires character operands.")
      } else {
        "WHERE clause operator requires character variables."
      },
      e$line
    )
  }
  if (e$node == "like") {
    if (!is.null(e$escape)) {
      abort_unsupported("LIKE ... ESCAPE in a WHERE statement", e$line)
    }
    call <- list(
      node = "call",
      name = "sqllike",
      args = list(e$lhs, e$rhs),
      line = e$line,
      construct = TRUE
    )
    e <- if (isTRUE(e$negate)) {
      list(node = "unary", op = "not", arg = call, line = e$line)
    } else {
      call
    }
  }
  e
}

# An unknown function: ERROR 68-185 at the name; PROC SQL writes "Function
# F could not be located." without a position.
an_unknown_fn <- function(e, st) {
  if (identical(st$context, "sql")) {
    abort_syntax(paste0("Function ", toupper(e$name), " could not be located."), e$line)
  }
  abort_syntax(
    paste0(
      "The function ",
      toupper(e$name),
      " is unknown, or cannot be accessed. (ERROR 68-185)"
    ),
    e$line,
    e$col,
    e$name
  )
}

an_call <- function(e, st) {
  if (!isTRUE(e$construct) && e$name %in% construct_fns) {
    an_unknown_fn(e, st)
  }
  lk <- lag_kind(e$name)
  # DIMn, LBOUNDn, HBOUNDn: the n-th dimension (also DIM(array, n))
  m <- regmatches(e$name, regexec("^(dim|lbound|hbound)([0-9]+)$", e$name))[[1]]
  if (length(m) == 3L) {
    e$name <- m[2]
    e$bound_dim <- as.integer(m[3])
  }
  if (e$name %in% c("dim", "lbound", "hbound")) {
    if (length(e$args) < 1 || e$args[[1]]$node != "var" || is.null(st$arrays[[e$args[[1]]$name]])) {
      abort_syntax(paste(toupper(e$name), "requires an array name"), e$line)
    }
    if (length(e$args) == 2L) {
      if (!identical(e$args[[2]]$node, "num") || !is.null(e$bound_dim)) {
        abort_unsupported(
          paste0(toupper(e$name), " with a dimension other than a constant"),
          e$line
        )
      }
      e$bound_dim <- as.integer(e$args[[2]]$value)
      e$args <- e$args[1]
    }
    if (length(e$args) > 2L) {
      abort_syntax(paste("too many arguments to", toupper(e$name)), e$line)
    }
    arr <- st$arrays[[e$args[[1]]$name]]
    n_dim <- max(1L, length(arr$dims))
    if (!is.null(e$bound_dim) && (e$bound_dim < 1L || e$bound_dim > n_dim)) {
      abort_unsupported(
        paste0(toupper(e$name), " of dimension ", e$bound_dim, " of an array with ", n_dim),
        e$line
      )
    }
    return(e)
  }
  if (e$name %in% c("put", "input")) {
    f <- e$fmt
    # PUT(char, name.) with only a character user format $NAME: $NAME applies
    if (
      e$name == "put" &&
        !f$char &&
        nzchar(f$name) &&
        is.null(user_fmt(f$name, FALSE)) &&
        !is.null(user_fmt(f$name, TRUE)) &&
        expr_type(e$args[[1]], st)$type == "char"
    ) {
      f$char <- TRUE
      f$text <- paste0("$", f$text)
      e$fmt <- f
    }
    known <- if (e$name == "put") fmt_known(f) else infmt_known(f)
    if (!known) {
      k <- if (e$name == "put") "format" else "informat"
      if (
        is.null(user_fmt(f$name, f$char, if (k == "informat") "invalue" else "value")) &&
          nzchar(f$name) &&
          !sas_known_format(f, k)
      ) {
        abort_syntax(
          sprintf(
            "The %s %s was not found or could not be loaded. (ERROR 48-59)",
            k,
            toupper(paste0(if (f$char) "$", f$name))
          ),
          e$line
        )
      }
      if (f$char || e$name == "input") {
        abort_unsupported(paste0(if (e$name == "put") "format " else "informat ", f$text), e$line)
      }
      abort_unsupported(paste0("format ", f$text), e$line)
    }
    if (e$name == "put") {
      check_format_width(f, e$line)
    }
    feature_check("function", e$name, e$line, st$context)
    if (
      is.null(
        if (e$name == "put") user_fmt(f$name, f$char) else user_fmt(f$name, f$char, "invalue")
      )
    ) {
      feature_check(if (e$name == "put") "format" else "informat", fmt_registry_name(f), e$line)
    }
    e$args <- lapply(e$args, an_expr, st = st)
    a <- expr_type(e$args[[1]], st)
    # PUT of a character expression with the format's default width: the
    # width is the working length of the expression (chr_buf_kind())
    if (e$name == "put" && a$type == "char" && is.na(fmt_width(f, TRUE))) {
      kind <- chr_buf_kind(e$args[[1]], "put")
      if (kind == "unknown" || (kind == "max" && identical(f$name, "quote"))) {
        abort_unsupported(
          paste0("PUT with the default width of ", f$text, " for this character expression"),
          e$line
        )
      }
      if (kind == "max") {
        e$put_default_w <- 32767L
      }
    }
    if (e$name == "input" && a$type == "num") {
      log_place("conv.n2c", e$args[[1]]$line %||% e$line, e$args[[1]]$col %||% e$col)
    }
    # PUT(123, $5.) writes the number with 5.; PUT('abc', 8.) writes the text with $8.
    if (
      e$name == "put" &&
        f$name == "" &&
        !is.na(f$w) &&
        is.na(f$d) &&
        f$char != (a$type == "char") &&
        is.null(user_fmt("", TRUE))
    ) {
      e$fmt <- fmt_spec("", f$w, NA_integer_, a$type == "char")
      return(e)
    }
    if (e$name == "put" && a$type == "num" && f$char && is.null(user_fmt(f$name, TRUE))) {
      abort_syntax(
        paste0("The format $", toupper(f$name), " was not found or could not be loaded"),
        e$line
      )
    }
    return(e)
  }
  if (e$name %in% var_info_fns) {
    if (length(e$args) != 1 || !e$args[[1]]$node %in% c("var", "array_ref")) {
      abort_syntax(paste(toupper(e$name), "requires a variable name"), e$line)
    }
    e$args <- lapply(e$args, an_expr, st = st)
    return(e)
  }
  if (!is.null(lk)) {
    if (identical(st$context, "where")) {
      feature_check("function", e$name, e$line, st$context)
    }
    if (length(e$args) != 1) {
      abort_syntax(paste0(toupper(e$name), " takes one argument"), e$line)
    }
    st$lag_sites <- st$lag_sites + 1L
    e$site <- st$lag_sites
    e$lag <- lk
  } else {
    spec <- fn_table[[e$name]]
    if (is.null(spec)) {
      if (!sas_known_function(e$name)) {
        an_unknown_fn(e, st)
      }
      abort_unsupported(paste0("function ", toupper(e$name), "()"), e$line)
    }
    if (!isTRUE(e$construct)) {
      feature_check("function", e$name, e$line, st$context)
    }
    if (identical(st$context, "where") && !isTRUE(e$construct)) {
      where_arg_types(e, st)
    }
    nargs <- sum(vapply(e$args, function(a) if (a$node == "of") 2L else 1L, integer(1)))
    # the accepted argument counts (feature registry, from the SAS inventory): more or fewer is a compile-time ERROR
    sas_n <- registry_arg_counts(e$name)
    if (!is.null(sas_n)) {
      if (!is.na(sas_n[2]) && length(e$args) > sas_n[2]) {
        e <- an_extra_args(e, st, sas_n[2])
      }
      if (length(e$args) < sas_n[1] && nargs < sas_n[1]) {
        abort_syntax(
          paste0(
            "The ",
            toupper(e$name),
            " function call does not have enough arguments (ERROR 71-185)"
          ),
          e$line,
          e$col,
          e$name
        )
      }
    }
    if (length(e$args) > spec$max && e$name %in% fn_max_exact) {
      e <- an_extra_args(e, st, spec$max)
    }
    if (length(e$args) > spec$max) {
      # optional arguments beyond those implemented here are not supported
      abort_unsupported(paste0("more than ", spec$max, " arguments to ", toupper(e$name)), e$line)
    }
    if (length(e$args) < spec$min && nargs < spec$min) {
      abort_syntax(paste0("wrong number of arguments to ", toupper(e$name)), e$line)
    }
  }
  e$args <- lapply(e$args, function(a) {
    if (a$node == "of") {
      if (!is.null(lk) || !identical(fn_table[[e$name]]$max, Inf)) {
        abort_unsupported(paste0("OF list in ", toupper(e$name)), e$line)
      }
      a$vars <- resolve_items(a$items, st, e$line)
      st$uses <- c(st$uses, a$vars)
      return(a)
    }
    an_expr(a, st)
  })
  # an OF list that matches no variable (sum(of zz:)) supplies no argument
  if (any(vapply(e$args, function(a) identical(a$node, "of"), logical(1)))) {
    n_res <- sum(vapply(
      e$args,
      function(a) if (identical(a$node, "of")) length(a$vars) else 1L,
      integer(1)
    ))
    n_min <- max(registry_arg_counts(e$name)[1] %|NA|% 0L, fn_table[[e$name]]$min %||% 0L)
    if (n_res < n_min) {
      abort_syntax(
        paste0(
          "The ",
          toupper(e$name),
          " function call does not have enough arguments (ERROR 71-185)"
        ),
        e$line,
        e$col,
        e$name
      )
    }
  }
  if (is.null(lk)) {
    e$args <- convert_fn_args(e, st)
  }
  # PRXPARSE of a constant pattern: compiled once at its call site (the
  # site's number, sas_fn_prxparse())
  if (e$name == "prxparse" && length(e$args) == 1L && identical(e$args[[1]]$node, "str")) {
    st$prx_sites <- (st$prx_sites %||% 0L) + 1L
    e$prx_site <- st$prx_sites
  }
  # LENGTHM: the working length of the argument (chr_buf_kind()); a
  # function result of the largest working length is 32767 bytes long
  if (e$name == "lengthm" && length(e$args) == 1L) {
    a1 <- e$args[[1]]
    kind <- chr_buf_kind(a1, "lengthm")
    if (kind == "max") {
      return(list(node = "num", value = 32767, text = "32767", line = e$line, col = e$col))
    }
    # (a number converted to text is a call that sasonr constructs)
    if (
      kind == "unknown" ||
        (identical(a1$node, "call") &&
          !isTRUE(a1$construct) &&
          !(a1$name %in% c("put", "input") && !is.na(a1$fmt$w %||% NA)))
    ) {
      abort_unsupported("LENGTHM of a function result", e$line)
    }
  }
  # DIF computes a difference: a character argument is converted to numeric
  # like any numeric operand (conversion NOTE, invalid data sets _ERROR_)
  if (
    !is.null(lk) &&
      lk$kind == "dif" &&
      length(e$args) &&
      e$args[[1]]$node != "of" &&
      expr_type(e$args[[1]], st)$type == "char"
  ) {
    a <- e$args[[1]]
    log_place("conv.c2n", a$line %||% e$line, a$col %||% e$col)
    e$args[[1]] <- list(
      node = "call",
      name = "cvt_c2n",
      args = list(a),
      line = a$line %||% e$line,
      col = a$col %||% e$col,
      construct = TRUE
    )
  }
  e
}

# A numeric operand of || in a DATA step is converted to character text: the
# conversion NOTE gives the place of the operand: a variable at its name, an
# arithmetic expression at its operator (binary: the operator between its
# operands; prefix -, + or NOT: that operator).  Other operands
# (constants, function calls, comparisons, parentheses) fail loud.
an_concat_n2c <- function(e, st) {
  for (a in list(e$lhs, e$rhs)) {
    if (expr_type(a, st)$type == "char") {
      next
    }
    place <- switch(
      a$node %||% "",
      var = c(a$line, a$col),
      binary = if (!is.null(a$col)) c(a$line, a$col),
      # (a prefix + on a character value: not supported)
      unary = if (
        length(a$span) && !(identical(a$op, "+") && expr_type(a$arg, st)$type == "char")
      ) {
        c(a$span[["line"]], a$span[["col"]])
      },
      NULL
    )
    if (length(place) != 2L) {
      abort_unsupported(
        "a numeric constant, function call or comparison as an operand of || (supported: a variable or an arithmetic expression)",
        a$line %||% e$line
      )
    }
    log_place("conv.n2c", place[1], place[2])
  }
  invisible()
}

# A call with more than `max` arguments is a compile-time ERROR.  When the
# stopped step is compiled again for what it leaves in WORK (`st$extra_args`,
# err_data_schema()), the call keeps its first `max` arguments and each extra
# argument still takes the type of the last declared argument: a mismatch is
# converted, with a place in the conversion NOTE.
an_extra_args <- function(e, st, max) {
  if (!isTRUE(st$extra_args)) {
    abort_syntax(
      paste0("The ", toupper(e$name), " function call has too many arguments (ERROR 72-185)"),
      e$line,
      e$col,
      e$name
    )
  }
  types <- fn_arg_types[[e$name]] %||% registry_arg_types(e$name, max)
  want <- if (length(types)) types[length(types)] else NA_character_
  if (is.na(want)) {
    abort_unsupported(
      paste0("the argument types of a ", toupper(e$name), " call with too many arguments"),
      e$line
    )
  }
  for (a in e$args[-seq_len(max)]) {
    if (a$node %in% c("of", "omitted")) {
      abort_unsupported(paste0("an extra OF list or omitted argument to ", toupper(e$name)), e$line)
    }
    a <- an_expr(a, st)
    if (expr_type(a, st)$type != want) {
      log_place(
        if (want == "char") "conv.n2c" else "conv.c2n",
        a$line %||% e$line,
        a$col %||% e$col
      )
    }
  }
  e$args <- e$args[seq_len(max)]
  ct <- ct_diag()
  ct$extra_args <- TRUE
  e
}

# A numeric argument passed where a function expects a character value is
# converted with BEST12. (right-aligned), and a character argument passed where
# it expects a number is read as with the BEST32. informat (invalid data sets
# _ERROR_).  Only functions whose argument types are listed in fn_arg_types
# convert; for the others a mismatch keeps the previous behaviour.
convert_fn_args <- function(e, st) {
  types <- fn_arg_types[[e$name]] %||% registry_arg_types(e$name, length(e$args))
  if (is.null(types)) {
    return(e$args)
  }
  lapply(seq_along(e$args), function(k) {
    a <- e$args[[k]]
    want <- if (k <= length(types)) types[k] else NA_character_
    if (is.na(want) || a$node %in% c("of", "omitted")) {
      return(a)
    }
    have <- expr_type(a, st)$type
    if (have == want) {
      return(a)
    }
    log_place(if (want == "char") "conv.n2c" else "conv.c2n", a$line %||% e$line, a$col %||% e$col)
    list(
      node = "call",
      name = if (want == "char") "cvt_n2c" else "cvt_c2n",
      args = list(a),
      line = a$line %||% e$line,
      col = a$col %||% e$col,
      construct = TRUE
    )
  })
}

# A character value as an IF condition is converted to numeric (a
# conversion NOTE at compile time), which sasonr does not support.  Checked
# here so that the step fails loud whether or not the IF runs: the analysed
# condition `e` of the statement at `line` (the compiled walk calls it for a
# condition that is not plainly numeric).
an_cond_check <- function(e, st, line) {
  if (expr_type(e, st)$type == "char") {
    abort_unsupported("character value used as a condition", e$line %||% line)
  }
  invisible()
}

# Statement annotation ----------------------------------------------------

check_format <- function(fmt, line) {
  if (is.null(fmt)) {
    return(invisible())
  }
  if (!fmt_known(fmt) || (fmt$name == "" && is.na(fmt$w) && !fmt$char)) {
    abort_unsupported(paste0("format ", fmt$text), line)
  }
  check_format_width(fmt, line)
  if (is.null(user_fmt(fmt$name, fmt$char))) feature_check("format", fmt_registry_name(fmt), line)
}

check_format_width <- function(fmt, line) {
  if (fmt$char || !is.null(user_fmt(fmt$name, fmt$char))) {
    return(invisible())
  }
  nm <- if (nzchar(fmt$name)) fmt$name else "w"
  # format widths outside the SAS range are an error ("Width specified for format X is invalid")
  rng <- num_fmt_width_range[[nm]]
  if (is.null(rng) && !is.null(fmt_base_name(nm)$sep)) {
    rng <- c(2, 10)
  }
  if (!is.null(rng) && !is.na(fmt$w) && (fmt$w < rng[1] || fmt$w > rng[2])) {
    abort_syntax(
      paste0(
        "Width specified for format ",
        toupper(if (nzchar(fmt$name)) fmt$name else "F"),
        " is invalid"
      ),
      line
    )
  }
  # PVALUE's default of 4 decimals needs a width of at least 5
  if (nm == "pvalue" && !is.na(fmt$w) && is.na(fmt$d) && fmt$w <= 4) {
    abort_syntax(
      sprintf(
        "The decimal specification of 4 must be less than the width specification of %d (ERROR 156-185)",
        fmt$w
      ),
      line
    )
  }
  if (
    !is.na(fmt$d) &&
      !is.na(fmt$w) &&
      fmt$d >= fmt$w &&
      nm %in% c("w", "f", "z", "comma", "dollar", "commax", "dollarx")
  ) {
    abort_syntax(paste0("Decimal specified for format ", fmt$text, " is invalid"), line)
  }
  invisible()
}


# The type of an assignment's target (from the value when the target is
# new); a value of the other type is converted (an_convert()). Returns the
# value.
assign_target_type <- function(st, name, value, line) {
  vt <- expr_type(value, st)
  inf <- st$info[[name]]
  if (is.na(inf$type)) {
    if (vt$type == "char" && vt$len > 32767L) {
      abort_unsupported(
        "a character expression result longer than 32767 bytes",
        line
      )
    }
    reg_var(
      st,
      name,
      vt$type,
      if (vt$type == "char") as.integer(vt$len) else NA_integer_
    )
  } else if (inf$type != vt$type) {
    value <- an_convert(value, inf$type, st, len = if (inf$type == "char") inf$len)
  }
  value
}

# The end of an assignment to a variable `s$target` after its value
# (the compiled walk, where the types differ, the target takes the type of a
# character value, or the value is a call of CATX, CAT, CATS or CATT).
an_assign_done <- function(s, st) {
  s$value <- assign_target_type(st, s$target$name, s$value, s$line)
  # CATX writes into a buffer as long as the target variable (or a
  # 200-byte buffer when the target is also an argument, runtime.R)
  if (s$value$node == "call" && s$value$name %in% c("catx", "cat", "cats", "catt")) {
    s$value$buf_len <- st$info[[s$target$name]]$len
    s$value$buf_self <- s$target$name %in% expr_reads(s$value)
  }
  s
}

# An implicit conversion (spec 01 P0-6): a character value used as a number
# is read as with the BEST32. informat (invalid data: missing, _ERROR_ and an
# "Invalid numeric data" NOTE naming the variable), a number used as a
# character value is written with BEST12.; the place of the
# operand goes to the conversion NOTE. Supported for a variable operand and a
# quoted string read as a number.
an_convert <- function(a, to, st, len = NULL) {
  # a variable, or a quoted string read as a number (the Invalid numeric data
  # NOTE then shows the value alone)
  if (!(identical(a$node, "var") || (to == "num" && identical(a$node, "str"))) || is.null(a$col)) {
    abort_unsupported(
      paste0(
        "automatic ",
        if (to == "num") "character-to-numeric" else "numeric-to-character",
        " conversion of a value other than a variable"
      ),
      a$line
    )
  }
  log_place(if (to == "num") "conv.c2n" else "conv.n2c", a$line, a$col)
  args <- if (to == "num") {
    c(
      list(a),
      if (identical(a$node, "var")) {
        list(list(node = "str", value = a$text %||% a$name, line = a$line))
      }
    )
  } else {
    c(
      list(a),
      if (!is.null(len)) {
        list(list(node = "num", value = len, text = as.character(len), line = a$line))
      }
    )
  }
  list(
    node = "call",
    name = if (to == "num") "cvt_c2n" else "cvt_n2c",
    args = args,
    line = a$line,
    col = a$col,
    construct = TRUE
  )
}

# Annotates the statements of a step and the statements in their blocks. The
# walk is compiled (src/analyze.cpp, see an_expr()): it handles assignments
# to a variable, IF, DO (iterative, WHILE, UNTIL, blocks), SELECT and the
# statements the analysis leaves as they are, and calls an_stmt_step_at()
# for the others.
an_stmts <- function(stmts, st) an_stmts_cpp(stmts, st, .an_cache$facts)

# The external file PUT writes to (FILE statement), or NULL for the log.
# Supported: FILE statements at the top level of the step that all name the
# same file, with no PUT executed before the first of them (so every PUT of
# the step goes to that file).  Anything else fails loud.
file_target <- function(stmts) {
  nested <- function(ss) stmt_any(ss, function(s) s$stmt == "file")
  has_put <- function(ss) stmt_any(ss, function(s) s$stmt == "put")
  if (any(vapply(stmts, function(s) nested(stmt_children(s)), logical(1)))) {
    f <- Find(function(s) nested(stmt_children(s)), stmts)
    abort_unsupported("FILE statement inside a conditional or DO block", f$line)
  }
  k <- which(vapply(stmts, function(s) s$stmt == "file", logical(1)))
  if (length(k) == 0) {
    return(NULL)
  }
  dests <- lapply(stmts[k], function(s) {
    d <- s$dest
    # FILE PRINT: the PUT lines go to the listing (sas_rt_print_file()); its
    # options are not modelled
    if (d$kind == "print") {
      if (isTRUE(s$opts$mod) || !identical(s$opts$lrecl, 32767L)) {
        abort_unsupported("FILE PRINT with MOD or LRECL=", s$line)
      }
      return(list(kind = "print"))
    }
    if (d$kind == "fileref") {
      path <- sas_rt_active()$filerefs[[d$ref]]
      if (is.null(path)) {
        abort_unsupported(
          paste0("FILE fileref ", toupper(d$ref), " (no FILENAME statement)"),
          s$line
        )
      }
      d <- list(kind = "path", path = path)
    }
    c(d, s$opts)
  })
  keys <- unique(vapply(dests, function(d) paste(d$kind, d$path %||% "", d$mod, d$lrecl), ""))
  if (length(keys) > 1) {
    abort_unsupported("several FILE destinations in one step", stmts[[k[2]]]$line)
  }
  if (dests[[1]]$kind == "log") {
    return(NULL)
  }
  if (k[1] > 1 && has_put(stmts[seq_len(k[1] - 1L)])) {
    abort_unsupported("PUT before the FILE statement of the step", stmts[[k[1]]]$line)
  }
  dests[[1]]
}

# an_stmt_step() with the statement's SAS line given to a fail-loud condition
# raised without one (a function or format the analysis calls on a constant).
# The handler runs only when a condition is signalled.
an_stmt_step_at <- function(x, st) {
  tryCatch(an_stmt_step(x, st), sasonr_unsupported = function(e) {
    if (!has_sas_line(e)) {
      ln <- x$line %||% x$w$line
      if (is.numeric(ln) && length(ln) == 1L && !is.na(ln)) {
        e <- cnd_at_line(e, as.integer(ln))
      }
    }
    stop(e)
  })
}

# The statements the compiled walk leaves to R. Returns the statement, or
# ast_open() (its block of statements, then `done`), or the rewritten DO
# OVER as `sasonr_an_redo` (the compiled walk goes on with it).
an_stmt_step <- function(s, st) {
  line <- s$line
  switch(
    s$stmt,
    declare = {
      if (s$class == "hiter") {
        a <- s$args
        if (
          length(a) != 1L ||
            !is.null(a[[1]]$tag) ||
            !identical(a[[1]]$value$node, "str") ||
            !identical(st$objects[[tolower(trimws(a[[1]]$value$value))]], "hash")
        ) {
          abort_unsupported(
            "DECLARE HITER other than over a hash object declared before it, named in quotes",
            line
          )
        }
        s$hash <- tolower(trimws(a[[1]]$value$value))
      }
      ds <- Find(function(a) identical(a$tag, "dataset"), s$args)
      # DATASET: 'name(options)': the data set read as SET reads it
      if (
        !is.null(ds) && identical(ds$value$node, "str") && grepl("(", ds$value$value, fixed = TRUE)
      ) {
        s$ds_read <- an_hash_dataset(ds$value$value, st, line)
      }
      st$obj_def[[s$name]] <- list(
        keys = character(),
        data = character(),
        dataset = if (!is.null(s$ds_read)) {
          s$ds_read$name
        } else if (!is.null(ds) && identical(ds$value$node, "str")) {
          tolower(trimws(ds$value$value))
        },
        vars = s$ds_read$out_names
      )
      if (!is.null(st$info[[s$name]]) || !is.null(st$objects[[s$name]])) {
        abort_unsupported(
          paste0("DECLARE of the name ", toupper(s$name), " that is used already"),
          line
        )
      }
      for (k in seq_along(s$args)) {
        s$args[[k]]$value <- an_expr(s$args[[k]]$value, st)
      }
      st$objects[[s$name]] <- s$class
    },
    method = {
      s$call <- an_expr(s$call, st)
    },
    assign = {
      if (s$target$node == "var" && s$target$name %in% c("_n_", "_error_")) {
        reg_var(st, s$target$name, "num", kind = "auto", disp = toupper(s$target$name))
        st$uses <- c(st$uses, s$target$name)
        s$value <- an_expr(s$value, st)
      } else if (s$target$node == "var") {
        # (assignments to other variables: the compiled walk)
        rlang::abort("an_stmt_step(): an assignment to a variable.", .internal = TRUE)
      } else {
        s$target <- an_expr(s$target, st)
        s$value <- an_expr(s$value, st)
        arr <- st$arrays[[s$target$name]]
        if (arr$type != expr_type(s$value, st)$type) {
          abort_unsupported("automatic type conversion in array assignment", line)
        }
      }
    },
    sum = if (identical(s$target$node, "array_ref")) {
      # a sum statement on an array element: the element (a constant
      # subscript) is retained and starts at 0; the values of a _TEMPORARY_
      # array are kept anyway
      s$target <- an_expr(s$target, st)
      arr <- st$arrays[[s$target$name]]
      if (arr$type != "num") {
        abort_unsupported("sum statement on character values", line)
      }
      if (!arr$temporary) {
        k <- if (length(s$target$index) == 1L && identical(s$target$index[[1]]$node, "num")) {
          s$target$index[[1]]$value - arr$lo + 1
        }
        if (is.null(k) || k < 1 || k > arr$dim || k != trunc(k)) {
          abort_unsupported(
            "sum statement on an array element with a subscript other than a constant",
            line
          )
        }
        v <- arr$elems[k]
        st$info[[v]]$retained <- TRUE
        if (is.null(st$info[[v]]$init)) st$info[[v]]$init <- 0
      }
      s$value <- an_expr(s$value, st)
      if (expr_type(s$value, st)$type != "num") {
        abort_unsupported("sum statement on character values", line)
      }
    } else {
      reg_var(st, s$target$name, "num", disp = s$target$text, retained = TRUE)
      if (is.null(st$info[[s$target$name]]$init)) {
        st$info[[s$target$name]]$init <- 0
      }
      s$value <- an_expr(s$value, st)
      if (var_type(st, s$target$name) != "num" || expr_type(s$value, st)$type != "num") {
        abort_unsupported("sum statement on character values", line)
      }
    },
    substr_assign = {
      # the SUBSTR statement (left of =) is registered as its own context of
      # SUBSTR (registry column contexts, "statement"); strict mode gates it
      # like any other function use
      feature_check("function", "substr", line, "statement")
      if (is.null(st$info[[s$var]])) {
        # an undeclared target is not supported
        abort_unsupported("SUBSTR assignment to an undeclared variable", line)
      }
      if (!identical(var_type(st, s$var), "char")) {
        abort_unsupported("SUBSTR assignment to a numeric variable", line)
      }
      st$uses <- c(st$uses, s$var)
      s$pos <- an_expr(s$pos, st)
      if (!is.null(s$len)) {
        s$len <- an_expr(s$len, st)
      }
      s$value <- an_expr(s$value, st)
      if (!identical(expr_type(s$pos, st)$type, "num")) {
        abort_unsupported("SUBSTR position must be numeric", line)
      }
      if (!is.null(s$len) && !identical(expr_type(s$len, st)$type, "num")) {
        abort_unsupported("SUBSTR length must be numeric", line)
      }
      if (!identical(expr_type(s$value, st)$type, "char")) {
        abort_unsupported("SUBSTR assignment of a numeric value", line)
      }
    },
    where = {
      s$cond <- an_where(s$cond, st)
    },
    do = {
      # DO OVER arr: DO _I_ = 1 TO DIM(arr) with each `arr` of the body the
      # element _I_ (the compiled walk goes on with the iterative DO)
      if (s$kind == "over") {
        arr <- st$arrays[[s$array]]
        if (is.null(arr)) {
          abort_syntax(paste0("'", s$array, "' is not an array"), line)
        }
        if (!arr$implicit) {
          abort_unsupported("DO OVER of an explicitly subscripted array (ERROR 184-185)", line)
        }
        reg_var(st, "_i_", "num", kind = "auto", disp = "_I_")
        num <- function(v) list(node = "num", value = v, text = as.character(v), line = line)
        s <- list(
          stmt = "do",
          kind = "iter",
          var = "_i_",
          var_text = "_I_",
          from = num(1),
          to = num(arr$dim),
          by = NULL,
          while_until = NULL,
          body = over_rewrite(s$body, s$array),
          line = line
        )
        st$over_index <- c(st$over_index, "_i_")
        return(structure(list(s = s), class = "sasonr_an_redo"))
      }
      if (s$kind != "list") {
        # (iterative DO, DO WHILE, DO UNTIL, DO blocks: the compiled walk)
        rlang::abort(paste0("an_stmt_step(): DO ", s$kind, "."), .internal = TRUE)
      }
      reg_var(st, s$var, disp = s$var_text)
      s$values <- lapply(s$values, an_expr, st = st)
      types <- vapply(s$values, function(v) expr_type(v, st)$type, character(1))
      if (length(unique(types)) > 1) {
        abort_syntax("DO value list mixes character and numeric values", line)
      }
      if (is.na(st$info[[s$var]]$type)) {
        lens <- vapply(s$values, function(v) expr_type(v, st)$len, integer(1))
        reg_var(st, s$var, types[1], if (types[1] == "char") max(lens) else NA_integer_)
      } else if (st$info[[s$var]]$type != types[1]) {
        abort_unsupported("automatic type conversion in DO list", line)
      }
      st$loop_depth <- st$loop_depth + (s$kind != "block")
      return(ast_open(s$body, function(v) {
        names(v) <- names(s$body)
        s["body"] <- list(v)
        st$loop_depth <- st$loop_depth - (s$kind != "block")
        s
      }))
    },
    leave = ,
    continue = if (st$loop_depth == 0) {
      abort_syntax(paste(toupper(s$stmt), "outside an iterative DO loop"), line)
    },
    set = ,
    merge = s <- an_reader(s, st),
    update = {
      # UPDATE master transaction; BY ...;
      if (length(s$datasets) != 2L) {
        abort_syntax("UPDATE needs a master and a transaction data set", line)
      }
      if (any(vapply(s$datasets, function(d) !is.null(d$options$in_var), NA))) {
        abort_unsupported("UPDATE with IN=", line)
      }
      s <- an_reader(s, st)
      if (is.null(s$by_spec)) abort_unsupported("UPDATE without BY", line)
    },
    input = {
      s$items <- lapply(s$items, function(it) {
        if (it$k != "var") {
          if (!is.null(it$v)) {
            it$v <- an_expr(it$v, st)
          }
          return(it)
        }
        if (is.null(it$fmt) && it$mode == "list" && !is.null(st$informats[[it$name]])) {
          it$fmt <- st$informats[[it$name]]
          it$mode <- "modified"
          it$char <- it$char || it$fmt$char
        }
        if (!is.null(it$fmt)) {
          if (!infmt_known(it$fmt)) {
            abort_unsupported(paste0("informat ", it$fmt$text), line)
          }
          uf <- user_fmt(it$fmt$name, it$fmt$char, "invalue")
          if (is.null(uf)) {
            feature_check("informat", fmt_registry_name(it$fmt), line)
          }
          if (isTRUE(uf$char)) it$char <- TRUE
        }
        inf <- st$info[[it$name]]
        if (!is.null(inf) && !is.na(inf$type)) {
          it$char <- inf$type == "char"
        } else if (it$char) {
          w <- switch(
            it$mode,
            column = it$to - it$from + 1L,
            list = 8L,
            if (!is.null(it$fmt)) infmt_default_w(it$fmt) else 8L
          )
          if (is.na(w)) {
            w <- 8L
          }
          reg_var(st, it$name, "char", vctrs::vec_cast(w, integer()), disp = it$text)
        } else {
          reg_var(st, it$name, "num", disp = it$text)
        }
        if (is.null(st$info[[it$name]])) {
          reg_var(st, it$name, disp = it$text)
        }
        if (!it$char && !is.null(it$fmt) && it$fmt$char) {
          abort_syntax(paste0("character informat ", it$fmt$text, " for numeric variable"), line)
        }
        it
      })
      st$readers <- c(st$readers, list(s))
    },
    infile = {
      if (!is.null(st$infile)) {
        abort_unsupported("more than one INFILE statement in a step", line)
      }
      if (identical(s$source$kind, "fileref")) {
        path <- sas_rt_active()$filerefs[[s$source$ref]]
        if (is.null(path)) {
          abort_unsupported(
            paste0("INFILE fileref ", toupper(s$source$ref), " (no FILENAME statement)"),
            line
          )
        }
        s$source <- list(kind = "file", path = path)
      }
      st$infile <- s
      if (!is.null(s$opts$end)) {
        reg_var(st, s$opts$end, "num", kind = "auto", retained = TRUE)
        st$info[[s$opts$end]]$kind <- "auto"
      }
    },
    datalines = {
      st$datalines <- s$lines
      st$dl <- s
    },
    retain = {
      for (g in s$groups) {
        vars <- resolve_items(g$vars, st, line, register = FALSE)
        for (k in seq_along(vars)) {
          init <- NULL
          # `retain a b c (0)` binds the list positionally; a bare value seeds every variable
          if (isTRUE(g$paren)) {
            if (k <= length(g$init)) init <- g$init[[k]]
          } else if (length(g$init) == 1) {
            init <- g$init[[1]]
          } else if (length(g$init) > 1) {
            init <- if (k <= length(g$init)) g$init[[k]] else list(node = "missing", code = ".")
          }
          type <- if (is.null(init)) {
            NA_character_
          } else if (init$node == "str") {
            "char"
          } else {
            "num"
          }
          len <- if (identical(type, "char")) max(1L, chr_bytes(init$value)) else NA_integer_
          if (is.null(st$info[[vars[k]]]) && is.null(init)) {
            st$retain_only <- c(st$retain_only, vars[k])
          }
          reg_var(
            st,
            vars[k],
            type,
            len,
            retained = TRUE,
            disp = attr(vars, "disp")[vars[k]] %|NA|% vars[k]
          )
          if (!is.null(init)) {
            st$info[[vars[k]]]$init <- const_value(init)
          }
          st$retain_stmt_vars <- c(st$retain_stmt_vars, vars[k])
        }
      }
    },
    length = {
      for (sp in s$specs) {
        vv <- resolve_items(sp$vars, st, line, register = FALSE)
        for (v in vv) {
          old_t <- st$info[[v]]$type
          if (!is.null(old_t) && !is.na(old_t) && old_t != sp$type) {
            abort_syntax(
              if (sp$type == "num") {
                paste0("Numeric length cannot be used with character variable ", v, ".")
              } else {
                paste0("Character length cannot be used with numeric variable ", v, ".")
              },
              line
            )
          }
          reg_var(
            st,
            v,
            sp$type,
            if (sp$type == "char") sp$len else NA_integer_,
            disp = attr(vv, "disp")[v] %|NA|% v
          )
          if (sp$type == "num") st$numlen[[v]] <- sp$len
        }
      }
    },
    format = {
      for (sp in s$specs) {
        check_format(sp$fmt, line)
        vv <- resolve_items(sp$vars, st, line, register = FALSE)
        for (v in vv) {
          if (is.null(st$info[[v]])) {
            # first seen in FORMAT: a $w. format fixes the type and length
            f <- sp$fmt
            if (isTRUE(f$char) && !is.na(f$w)) {
              reg_var(st, v, "char", f$w, disp = attr(vv, "disp")[v] %|NA|% v)
            } else {
              reg_var(st, v, disp = attr(vv, "disp")[v] %|NA|% v)
            }
          }
          st$formats[[v]] <- sp$fmt
        }
      }
    },
    label = {
      st$labels[names(s$labels)] <- s$labels
      # a LABEL statement fixes the position of a variable it names first;
      # a variable named only in LABEL is not created (dropped in an_step)
      for (v in names(s$labels)) {
        if (is.null(st$info[[v]])) {
          reg_var(st, v, disp = s$texts[[v]] %||% v)
          st$info[[v]]$label_only <- TRUE
        }
      }
    },
    informat = {
      for (sp in s$specs) {
        if (is.null(sp$fmt)) {
          next
        }
        if (!infmt_known(sp$fmt)) {
          abort_unsupported(paste0("informat ", sp$fmt$text), line)
        }
        if (is.null(user_fmt(sp$fmt$name, sp$fmt$char, "invalue"))) {
          feature_check("informat", fmt_registry_name(sp$fmt), line)
        }
        vv <- resolve_items(sp$vars, st, line, register = FALSE)
        for (v in vv) {
          dv <- attr(vv, "disp")[v] %|NA|% v
          if (is.null(st$info[[v]])) {
            if (sp$fmt$char) {
              reg_var(st, v, "char", if (is.na(sp$fmt$w)) 8L else sp$fmt$w, disp = dv)
            } else {
              reg_var(st, v, "num", disp = dv)
            }
          }
          st$informats[[v]] <- sp$fmt
        }
      }
    },
    attrib = {
      for (g in s$groups) {
        vv <- resolve_items(g$vars, st, line, register = FALSE)
        for (v in vv) {
          dv <- attr(vv, "disp")[v] %|NA|% v
          if (!is.null(g$len)) {
            reg_var(
              st,
              v,
              g$len$type,
              if (g$len$type == "char") g$len$len else NA_integer_,
              disp = dv
            )
          }
          if (!is.null(g$len) && g$len$type == "num") {
            st$numlen[[v]] <- g$len$len
          }
          if (!is.null(g$format)) {
            check_format(g$format, line)
            if (is.null(st$info[[v]])) {
              reg_var(
                st,
                v,
                if (g$format$char) "char" else "num",
                if (g$format$char) (if (is.na(g$format$w)) 8L else g$format$w) else NA_integer_,
                disp = dv
              )
            }
            st$formats[[v]] <- g$format
          }
          if (!is.null(g$informat)) {
            if (!infmt_known(g$informat)) {
              abort_unsupported(paste0("informat ", g$informat$text), line)
            }
            if (is.null(user_fmt(g$informat$name, g$informat$char, "invalue"))) {
              feature_check("informat", fmt_registry_name(g$informat), line)
            }
            if (is.null(st$info[[v]]) && isTRUE(g$informat$char) && !is.na(g$informat$w)) {
              reg_var(st, v, "char", g$informat$w, disp = dv)
            }
            st$informats[[v]] <- g$informat
          }
          if (!is.null(g$label)) {
            st$labels[v] <- g$label
          }
          if (is.null(st$info[[v]])) reg_var(st, v, disp = dv)
        }
      }
    },
    # (KEEP, DROP, RENAME, BY, FILE, OUTPUT, DELETE and null statements: the
    # compiled walk leaves them as they are)
    array = an_array(s, st),
    put = {
      # a[*]: the values of all elements
      if (any(vapply(s$items, function(it) identical(it$kind, "array_all"), NA))) {
        s$items <- unlist(
          lapply(s$items, function(it) {
            if (!identical(it$kind, "array_all")) {
              return(list(it))
            }
            arr <- st$arrays[[it$name]]
            if (is.null(arr) || arr$temporary) {
              abort_unsupported(
                paste0("PUT ", toupper(it$name), "{*} of a _TEMPORARY_ array"),
                line
              )
            }
            lapply(arr$elems, function(v) {
              list(kind = "value", name = v, text = st$info[[v]]$disp %||% v)
            })
          }),
          recursive = FALSE
        )
      }
      if (length(s$items) == 1L && identical(s$items[[1]]$kind, "all")) {
        if (!is.null(st$file)) {
          abort_unsupported("PUT _ALL_ to a FILE", line)
        }
        st$put_all <- TRUE
        return(s)
      }
      s$items <- lapply(s$items, function(it) {
        if (it$kind == "lit") {
          return(it)
        }
        if (!is.null(it$ref)) {
          arr <- st$arrays[[it$name]]
          if (arr$temporary && it$kind == "named") {
            abort_unsupported(
              paste0("PUT ", toupper(it$name), "{...}= of a _TEMPORARY_ array"),
              line
            )
          }
          if (any(arr$elems %in% names(st$formats))) {
            abort_unsupported(
              paste0(
                "PUT of an element of array ",
                toupper(it$name),
                " whose elements have formats"
              ),
              line
            )
          }
          it$ref <- an_expr(it$ref, st)
          return(it)
        }
        if (it$kind != "ptr" && is.null(st$info[[it$name]]) && isTRUE(it$fmt$char)) {
          reg_var(st, it$name, "char", if (is.na(it$fmt$w)) 8L else it$fmt$w, disp = it$text)
        }
        if (it$kind == "ptr") {
          if (!is.null(it$v)) {
            it$v <- an_expr(it$v, st)
          }
          return(it)
        }
        an_expr(list(node = "var", name = it$name, text = it$text, line = line), st)
        # a character user format on a numeric variable: SAS looks for the
        # numeric format of that name (ERROR 48-59 when there is none)
        f <- it$fmt
        if (
          isTRUE(f$char) &&
            nzchar(f$name %||% "") &&
            identical(st$info[[it$name]]$type, "num") &&
            !is.null(user_fmt(f$name, TRUE)) &&
            is.null(user_fmt(f$name, FALSE))
        ) {
          abort_syntax(
            sprintf(
              "The format %s was not found or could not be loaded. (ERROR 48-59)",
              toupper(f$name)
            ),
            line
          )
        }
        # a SAS character format on a numeric variable: the WARNING, then
        # ERROR 48-59 under the format when no numeric format has that name
        # ($QUOTE., $CHAR.); $w. writes the value with w.
        if (
          isTRUE(f$char) &&
            identical(st$info[[it$name]]$type, "num") &&
            is.null(user_fmt(f$name %||% "", TRUE))
        ) {
          warn <- sprintf(
            "WARNING: Variable %s has already been defined as numeric.",
            st$info[[it$name]]$disp %||% it$name
          )
          if (nzchar(f$name %||% "") && isTRUE(st$extra_args)) {
            # the step is compiled again after an earlier ERROR: this ERROR is
            # written after it, at its own line (err_data_schema())
            if (!f$name %in% c("quote", "char")) {
              abort_unsupported(
                paste0("the character format ", f$text, " on a numeric variable"),
                line
              )
            }
            ct <- ct_diag()
            ct$secondary <- c(
              ct$secondary,
              list(list(
                line = line,
                col = it$fmt_col,
                token = f$text,
                before = warn,
                text = sprintf(
                  "ERROR 48-59: The format %s was not found or could not be loaded.",
                  toupper(f$name)
                )
              ))
            )
          } else if (nzchar(f$name %||% "")) {
            if (!f$name %in% c("quote", "char")) {
              abort_unsupported(
                paste0("the character format ", f$text, " on a numeric variable"),
                line
              )
            }
            rlang::abort(
              sprintf(
                "Syntax error: The format %s was not found or could not be loaded. (ERROR 48-59) (SAS line %d)",
                toupper(f$name),
                line
              ),
              class = c("sasonr_syntax_error", "sasonr_error"),
              sas_line = line,
              sas_col = it$fmt_col,
              sas_token = f$text,
              sas_before = warn,
              sas_wrap = TRUE
            )
          }
          if (!nzchar(f$name %||% "")) {
            ct <- ct_diag()
            ct$notes <- c(ct$notes, warn)
            it$fmt <- list(
              name = "",
              w = f$w,
              d = NA_integer_,
              char = FALSE,
              text = paste0(f$w, ".")
            )
          }
        }
        check_format(it$fmt, line)
        it
      })
    },
    call = {
      if (s$routine %in% c("missing", "sortn", "sortc")) {
        targets <- list()
        for (a in s$args) {
          if (a$node == "of") {
            for (v in resolve_items(a$items, st, line)) {
              targets <- c(targets, list(list(node = "var", name = v, line = line)))
            }
          } else if (a$node == "var") {
            if (is.null(st$info[[a$name]])) {
              reg_var(st, a$name, disp = a$text %||% a$name)
            }
            targets <- c(targets, list(a))
          } else if (a$node == "array_ref") {
            targets <- c(targets, list(an_expr(a, st)))
          } else {
            abort_syntax(paste0("CALL ", toupper(s$routine), " arguments must be variables"), line)
          }
        }
        s$targets <- targets
        s$args <- list()
        types <- vapply(targets, function(t) expr_type(t, st)$type, "")
        if (s$routine == "sortn" && any(types != "num")) {
          abort_syntax("CALL SORTN requires numeric variables", line)
        }
        # SORTC takes character variables; all-numeric arguments sort too
        # (the numeric order); a mix of the two is refused (an execution ERROR
        # there)
        if (s$routine == "sortc" && !all(types == "char") && !all(types == "num")) {
          abort_syntax("CALL SORTC requires character variables", line)
        }
      } else if (s$routine == "execute" && length(s$args)) {
        # CALL EXECUTE takes a character value: a numeric argument is converted
        # with BEST12. (right-aligned), at compile time
        s$args <- lapply(s$args, an_expr, st = st)
        a <- s$args[[1]]
        if (expr_type(a, st)$type != "char") {
          log_place("conv.n2c", a$line %||% s$line, a$col %||% s$col)
          s$args[[1]] <- list(
            node = "call",
            name = "cvt_n2c",
            args = list(a),
            line = a$line %||% s$line,
            col = a$col %||% s$col,
            construct = TRUE
          )
        }
      } else {
        s$args <- lapply(s$args, an_expr, st = st)
      }
    }
  )
  s
}

const_value <- function(e) {
  switch(
    e$node,
    num = e$value,
    str = e$value,
    missing = if (e$code == ".") NA_real_ else sas_na(e$code)
  )
}

# The body of DO OVER `arr`: each reference to `arr` without a subscript
# becomes the element _I_.
over_rewrite <- function(x, arr) {
  if (!is.list(x)) {
    return(x)
  }
  if (identical(x$node, "var") && identical(x$name, arr)) {
    return(list(
      node = "array_ref",
      name = arr,
      index = list(list(node = "var", name = "_i_", text = "_I_", line = x$line)),
      line = x$line
    ))
  }
  if (identical(x$stmt, "do") && identical(x$kind, "over")) {
    return(x)
  }
  y <- lapply(x, over_rewrite, arr = arr)
  attributes(y) <- attributes(x)
  y
}

# The element position (1-based, row-major) of a reference whose subscripts
# are all constants after truncation toward zero and in range; NULL otherwise.
array_const_pos <- function(e, arr) {
  dims <- if (length(arr$dims)) arr$dims else arr$dim
  los <- if (length(arr$los)) arr$los else arr$lo
  if (length(e$index) != length(dims)) {
    return(NULL)
  }
  pos <- 0
  for (j in seq_along(dims)) {
    k <- const_num_value(e$index[[j]])
    if (is.null(k)) {
      return(NULL)
    }
    k <- trunc(k)
    if (is.na(k) || k < los[j] || k >= los[j] + dims[j]) {
      return(NULL)
    }
    pos <- pos * dims[j] + (k - los[j])
  }
  as.integer(pos) + 1L
}

# The element variable of a reference to a non-temporary array whose
# subscripts are all constants after truncation toward zero and in range;
# NULL when it stays a reference (a temporary array, a missing or
# non-constant subscript, or an out-of-range one).
array_const_elem <- function(e, arrays) {
  arr <- arrays[[e$name]]
  if (is.null(arr) || isTRUE(arr$temporary)) {
    return(NULL)
  }
  pos <- array_const_pos(e, arr)
  if (is.null(pos)) {
    return(NULL)
  }
  arr$elems[pos]
}

# The literal value of element `pos` of a temporary array: its initial value
# (a missing value or blanks for an element without one).
array_temp_value_node <- function(arr, pos, line) {
  v <- if (!is.null(arr$init) && pos <= length(arr$init)) arr$init[[pos]] else NULL
  if (identical(arr$type, "char")) {
    s <- if (is.character(v) && length(v) == 1L) v else ""
    return(list(node = "str", value = sas_as_char(s, arr$len), line = line))
  }
  if (!is.numeric(v) || length(v) != 1L) {
    v <- NA_real_
  }
  list(node = "num", value = v, text = format(v, digits = 17), kind = "num", line = line)
}

# Replace the constant element references throughout `x`; changed$value
# records whether any reference was replaced.
array_const_resolve <- function(x, arrays, changed) {
  if (!is.list(x)) {
    return(x)
  }
  if (identical(x[["node"]], "array_ref")) {
    elem <- array_const_elem(x, arrays)
    if (!is.null(elem)) {
      changed$value <- TRUE
      return(structure(
        list(
          node = "var",
          name = elem,
          text = elem,
          line = x$line,
          col = x$col
        ),
        class = c("sas_var", "sas_node")
      ))
    }
  }
  at <- attributes(x)
  out <- lapply(x, array_const_resolve, arrays = arrays, changed = changed)
  attributes(out) <- at
  out
}

# The statements with their constant non-temporary array references replaced
# by the element variables, or NULL when there was no such reference.
array_const_resolve_stmts <- function(stmts, arrays) {
  if (
    is.null(stmts) ||
      !length(arrays) ||
      !any(!vapply(arrays, function(a) isTRUE(a$temporary), NA))
  ) {
    return(NULL)
  }
  changed <- new.env(parent = emptyenv())
  changed$value <- FALSE
  out <- array_const_resolve(stmts, arrays, changed)
  if (isTRUE(changed$value)) out else NULL
}

# Whether an array reference is a read the public sas_array() can serve: one
# subscript per dimension, at least one subscript that reads a variable and
# every other one a constant.  A temporary array qualifies only when it is
# read-only in the step (`temp_ok`).  A reference with a constant in-range
# subscript was already replaced by its element variable or literal value;
# the ones left here are dynamic reads, out-of-range or malformed references.
array_public_read <- function(e, arrays, temp_ok = character()) {
  arr <- arrays[[e$name]]
  if (is.null(arr)) {
    return(FALSE)
  }
  dims <- if (length(arr$dims)) arr$dims else arr$dim
  if (isTRUE(arr$temporary)) {
    if (!e$name %in% temp_ok || !length(dims) || anyNA(dims) || any(dims < 1)) {
      return(FALSE)
    }
  }
  if (length(e$index) != length(dims)) {
    return(FALSE)
  }
  dynamic <- FALSE
  for (idx in e$index) {
    if (length(expr_reads(idx))) {
      dynamic <- TRUE
    } else if (is.null(const_num_value(idx))) {
      return(FALSE)
    }
  }
  dynamic
}

# Mark the array references in read positions `sas_array = TRUE`; a
# read-only temporary array with a constant in-range subscript becomes its
# literal value.  Assignment and sum targets, PUT items and the VNAME-family
# arguments keep the row-wise path (NULL when nothing changed).
array_mark_reads <- function(x, arrays, temp_ok, changed) {
  if (!is.list(x)) {
    return(x)
  }
  if (identical(x[["stmt"]], "put")) {
    return(x)
  }
  if (identical(x[["node"]], "call") && x$name %in% var_info_fns) {
    return(x)
  }
  if (identical(x[["node"]], "array_ref")) {
    arr <- arrays[[x$name]]
    if (!is.null(arr) && isTRUE(arr$temporary) && x$name %in% temp_ok) {
      pos <- array_const_pos(x, arr)
      if (!is.null(pos)) {
        changed$value <- TRUE
        return(array_temp_value_node(arr, pos, x$line))
      }
      # a constant subscript outside the bounds stays row-wise for the error
      if (all(vapply(x$index, function(idx) !is.null(const_num_value(idx)), NA))) {
        if (isTRUE(x$sas_array)) {
          x$sas_array <- NULL
          changed$value <- TRUE
        }
        return(x)
      }
    }
    if (!isTRUE(x$sas_array) && array_public_read(x, arrays, temp_ok)) {
      x$sas_array <- TRUE
      changed$value <- TRUE
    }
    return(x)
  }
  at <- attributes(x)
  nm <- names(x)
  out <- x
  for (i in seq_along(x)) {
    v <- x[[i]]
    if (!is.list(v)) {
      next
    }
    if (i <= length(nm) && nm[i] %in% c("target", "targets")) {
      next
    }
    out[[i]] <- array_mark_reads(v, arrays, temp_ok, changed)
  }
  attributes(out) <- at
  out
}

# The statements with their public array reads marked, or NULL when there was
# nothing new to mark.
array_mark_reads_stmts <- function(stmts, arrays) {
  if (is.null(stmts) || !length(arrays)) {
    return(NULL)
  }
  temp_ok <- array_temp_readonly(stmts, arrays)
  changed <- new.env(parent = emptyenv())
  changed$value <- FALSE
  out <- array_mark_reads(stmts, arrays, temp_ok, changed)
  if (isTRUE(changed$value)) out else NULL
}

# Whether any array reference that still forces the row-wise path is left
# (an unmarked read, a write target, a PUT item or a temporary array).
array_has_forced_ref <- function(x) {
  stack <- list(x)
  top <- 1L
  while (top > 0L) {
    v <- stack[[top]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (!is.list(v)) {
      next
    }
    if (identical(v[["node"]], "array_ref") && !isTRUE(v$sas_array)) {
      return(TRUE)
    }
    k <- length(v)
    if (k) {
      if (top + k > length(stack)) {
        length(stack) <- 2L * (top + k)
      }
      stack[top + seq_len(k)] <- v
      top <- top + k
    }
  }
  FALSE
}

an_array <- function(s, st) {
  line <- s$line
  type <- if (s$char) "char" else "num"
  len <- if (s$char) (if (is.na(s$len)) 8L else s$len) else NA_integer_
  elems <- character()
  if (!s$temporary) {
    elems <- resolve_items(s$items, st, line, register = FALSE)
    if (length(elems) == 0) {
      if (is.na(s$dim)) {
        abort_syntax("array with {*} needs elements", line)
      }
      elems <- paste0(s$name, seq_len(s$dim))
    }
  } else if (length(s$items) > 0) {
    abort_syntax("_TEMPORARY_ arrays cannot list elements", line)
  }
  if (!s$char && length(elems) > 0) {
    # without $, an array of variables already defined as character is a
    # character array (it takes the type of the existing variables)
    known <- vapply(elems, function(v) st$info[[v]]$type %||% NA_character_, "")
    if (any(known %in% "char", na.rm = TRUE)) {
      if (anyNA(known)) {
        abort_unsupported(
          paste("array", s$name, "of existing character and new variables without $"),
          line
        )
      }
      if (all(known == "char")) {
        type <- "char"
        len <- st$info[[elems[1]]]$len
      }
    }
  }
  dim <- if (is.na(s$dim)) length(elems) else s$dim
  if (!s$temporary && length(elems) != dim) {
    abort_syntax("array dimension does not match its elements", line)
  }
  init <- if (is.null(s$init)) NULL else lapply(s$init, const_value)
  if (!is.null(init) && length(init) > dim) {
    abort_syntax("too many initial values for array", line)
  }
  for (k in seq_along(elems)) {
    iv <- if (!is.null(init) && k <= length(init)) init[[k]] else NULL
    reg_var(
      st,
      elems[k],
      type,
      len,
      retained = !is.null(iv),
      init = iv,
      disp = (attr(elems, "disp") %||% character())[elems[k]] %|NA|% elems[k]
    )
    if (st$info[[elems[k]]]$type != type) abort_syntax(paste("array", s$name, "mixes types"), line)
  }
  # the elements keep the length they already have (LENGTH before ARRAY):
  # an assignment to an element stores with the element's length; an element
  # reference as a value has the length of the longest element
  elem_lens <- NULL
  if (type == "char" && length(elems) > 0) {
    lens <- vapply(elems, function(v) as.integer(st$info[[v]]$len %||% NA_integer_), 1L)
    if (anyNA(lens)) {
      abort_unsupported(paste("array", s$name, "of character variables without a length"), line)
    }
    len <- max(lens)
    if (any(lens != len)) {
      elem_lens <- unname(lens)
    }
  }
  st$arrays[[s$name]] <- list(
    name = s$name,
    elems = elems,
    temporary = s$temporary,
    dim = dim,
    lo = s$lo,
    # a multi-dimensional array: the size and lower bound of each dimension
    dims = if (!is.null(s$dims)) as.integer(s$dims),
    los = attr(s$dims, "lo"),
    implicit = isTRUE(s$implicit),
    type = type,
    len = len,
    # the length of each element when they differ (else NULL)
    elem_lens = elem_lens,
    init = init
  )
  invisible()
}

an_reader <- function(s, st) {
  line <- s$line
  # every data set of the statement that does not exist is an ERROR of its
  # own (one per missing member of a numbered range list), all at compile time
  ds_names <- vapply(s$datasets, `[[`, "", "name")
  gone <- unique(ds_names[vapply(st$meta[ds_names], is.null, NA)])
  if (length(gone)) {
    msgs <- ds_missing_text(gone)
    # (they follow the last line of the statement)
    sasonr_abort(
      msgs[1],
      "sasonr_runtime_error",
      s$end_line %||% line,
      sas_also = if (length(msgs) > 1L) paste0("ERROR: ", msgs[-1]),
      sas_missing_ds = gone
    )
  }
  # the statement's own variables enter the PDV before the variables of its
  # data sets: the IN= variables (data set order), then the END=, NOBS= and
  # POINT= variables (in the order written)
  for (ds in s$datasets) {
    if (!is.null(ds$options$in_var)) {
      reg_var(st, ds$options$in_var, "num", kind = "auto", retained = TRUE)
    }
  }
  for (a in s$opt_vars %||% c(s$end, s$nobs, s$point)) {
    reg_var(st, a, "num", kind = "auto", retained = TRUE)
  }
  for (k in seq_along(s$datasets)) {
    ds <- s$datasets[[k]]
    m <- st$meta[[ds$name]]
    o <- ds$options
    # KEEP=/DROP=/RENAME=: the input role of the data set option component
    plan <- ds_in_plan(m@names, o, ds$name, line)
    vars <- plan$vars
    out_names <- plan$names
    # the metadata of the variables looked up once (hashed matches, not a
    # scan per variable); the lengths, informats, formats and labels that the
    # step does not have yet are added at once (the first of a name wins, as
    # assignments that skip a name already given)
    m_type <- descriptor_lookup(m, "types", vars)
    m_len <- descriptor_lookup(m, "lengths", vars)
    m_inf <- descriptor_lookup(m, "informats", vars)
    m_fmt <- descriptor_lookup(m, "formats", vars)
    m_lab <- descriptor_lookup(m, "labels", vars)
    m_disp <- descriptor_lookup(m, "disp", vars)
    absent <- function(cur) vapply(list_lookup(cur, out_names), is.null, NA)
    is_char <- vapply(m_type, identical, NA, "char")
    has <- function(x) !vapply(x, is.null, NA)
    num_ok <- !is_char &
      has(m_len) &
      vapply(m_len, function(l) is.null(l) || !is.na(l), NA) &
      absent(st$numlen)
    inf_ok <- has(m_inf) & absent(st$informats)
    fmt_ok <- has(m_fmt) & absent(st$formats)
    lab_ok <- has(m_lab) & !out_names %in% names(st$labels)
    # a variable whose length came from an earlier input data set and is
    # longer here: the WARNING about multiple lengths, once per variable
    # (a LENGTH statement before the statement sets the length: no WARNING)
    in_len <- ifelse(
      is_char,
      vapply(m_len, function(l) if (is.null(l)) NA_integer_ else as.integer(l), 1L),
      vapply(m_len, function(l) if (is.null(l) || is.na(l)) 8L else as.integer(l), 1L)
    )
    prev <- list_lookup(st$ds_len, out_names)
    for (j in which(!vapply(prev, is.null, NA))) {
      nm <- out_names[j]
      if (!is.na(in_len[j]) && in_len[j] > prev[[j]] && !nm %in% st$ds_len_warned) {
        st$ds_len_warned <- c(st$ds_len_warned, nm)
        ct <- ct_diag()
        ct$notes <- c(
          ct$notes,
          sprintf(
            "WARNING: Multiple lengths were specified for the variable %s by input data set(s). This can cause truncation of data.",
            st$info[[nm]]$disp %||% nm
          )
        )
      }
    }
    known <- if (is.environment(st$info)) {
      vapply(out_names, exists, NA, envir = st$info, inherits = FALSE)
    } else {
      out_names %in% names(st$info)
    }
    fresh <- !known & !is.na(in_len)
    fresh <- fresh & !duplicated(out_names)
    if (any(fresh)) {
      st$ds_len <- c(st$ds_len, stats::setNames(as.list(in_len[fresh]), out_names[fresh]))
    }
    for (j in seq_along(vars)) {
      v <- vars[j]
      reg_var(
        st,
        out_names[j],
        m_type[[j]],
        if (is_char[j]) m_len[[j]] else NA_integer_,
        retained = TRUE,
        disp = if (out_names[j] == v) m_disp[[j]] %||% v else out_names[j]
      )
    }
    add_new <- function(cur, vals, ok) {
      at <- which(ok)
      at <- at[!duplicated(out_names[at])]
      if (!length(at)) {
        return(cur)
      }
      c(cur, stats::setNames(vals[at], out_names[at]))
    }
    st$numlen <- add_new(st$numlen, m_len, num_ok)
    st$informats <- add_new(st$informats, m_inf, inf_ok)
    st$formats <- add_new(st$formats, m_fmt, fmt_ok)
    if (any(lab_ok)) {
      lab_vals <- vapply(m_lab, function(x) if (is.null(x)) NA_character_ else x, "")
      st$labels <- add_new(st$labels, lab_vals, lab_ok)
    }
    s$datasets[[k]]$vars <- vars
    s$datasets[[k]]$out_names <- out_names
    if (!is.null(o$in_var)) {
      reg_var(st, o$in_var, "num", kind = "auto", retained = TRUE)
      st$info[[o$in_var]]$kind <- "auto"
    }
  }
  # WHERE= is evaluated against the renamed input variables.
  for (k in seq_along(s$datasets)) {
    w <- s$datasets[[k]]$options$where
    if (is.null(w)) {
      next
    }
    on_file <- s$datasets[[k]]$out_names
    if (!is.null(on_file)) {
      miss <- setdiff(expr_var_names(w), on_file)
      if (length(miss) > 0) {
        abort_syntax(
          sprintf("Variable %s is not on file WORK.%s.", miss[1], toupper(s$datasets[[k]]$name)),
          line
        )
      }
    }
    s$datasets[[k]]$options$where <- an_where(w, st)
  }
  # POINT=: direct access by observation number. The variable is not written
  # to output data sets; END= is never set; data set options that select
  # observations, a WHERE statement or BY are not supported with it.
  if (!is.null(s$point)) {
    if (!is.null(st$by)) {
      abort_unsupported("SET with POINT= and BY", line)
    }
    for (d in s$datasets) {
      if (any(c("where", "firstobs", "obs") %in% names(d$options))) {
        abort_unsupported("SET with POINT= and WHERE=, FIRSTOBS= or OBS=", line)
      }
    }
    reg_var(st, s$point, "num", disp = s$point)
    if (!identical(st$info[[s$point]]$type, "num")) {
      abort_syntax(paste0("the POINT= variable ", toupper(s$point), " is not numeric"), line)
    }
    st$info[[s$point]]$kind <- "auto"
    st$info[[s$point]]$retained <- TRUE
    st$has_point <- TRUE
  }
  for (a in c(s$end, s$nobs)) {
    reg_var(st, a, "num", kind = "auto", retained = TRUE)
    st$info[[a]]$kind <- "auto"
  }
  st$n_ds <- (st$n_ds %||% 0L) + 1L
  s$ds_k <- st$n_ds
  s$by_spec <- if (length(st$by_of) >= s$ds_k) st$by_of[[s$ds_k]]
  register_by_flags(st, s$by_spec)
  st$readers <- c(st$readers, list(s))
  s
}

# The name of `name` as written in the variable-list items (else `name`).
ds_item_text <- function(items, name) {
  for (it in items) {
    if (identical(it$kind, "name") && identical(it$name, name)) return(it$text %||% name)
  }
  name
}

resolve_ds_items <- function(items, vars, line) {
  vctrs::list_unchop(
    lapply(items, function(it) {
      switch(
        it$kind,
        name = it$name,
        range = expand_numbered_range(it$from, it$to, line),
        prefix = vars[startsWith(vars, it$prefix)],
        abort_unsupported("this variable list form in a data set option", line)
      )
    }),
    ptype = character(),
    name_spec = rlang::zap()
  )
}

# Main entry --------------------------------------------------------------

#' Analyse a parsed DATA step
#'
#' @param step One element of `sas_parse(code)$steps`.
#' @param meta Named list of input data set metadata: `sas_descriptor` values
#'   (the class of `sas_descriptor()` and of a session's `meta`), keyed by
#'   member name.
#' @param level `"auto"` or a forced level (`"L3"`).
#' @return A list describing the PDV, annotated statements, and the level.
#' @examples
#' p <- sas_parse("data b; do i = 1 to 3; s + i; output; end; run;")
#' a <- sas_analyze(p$steps[[1]])
#' a$level
#' @export
sas_analyze <- function(step, meta = list(), level = "auto") {
  st <- new_state(meta)
  st$info <- info_store()
  st$extra_args <- isTRUE(step$extra_args)
  # BY first: FIRST./LAST. variables may be referenced anywhere in the step.
  # Each BY statement belongs to the SET or MERGE statement before it (DO
  # loops and IF branches included, the DOW pattern).
  stmts <- step$stmts
  by <- reader_by_specs(stmts)
  st$by_of <- by$of
  if (length(by$all)) {
    st$by <- by$all[[1]]
  }
  st$file <- file_target(stmts)
  # Arrays are declared before use; declare them in order while annotating.
  stmts <- an_stmts(stmts, st)
  # the arithmetic of the assignments (missing-value places, mv_zone.R)
  stmts <- mv_zone_stmts(stmts)
  for (v in st$order) {
    if (isTRUE(st$info[[v]]$label_only) && !v %in% st$uses) {
      st$order <- setdiff(st$order, v)
      st$info[[v]] <- NULL
    }
  }
  for (v in st$order) {
    inf <- st$info[[v]]
    if (is.na(inf$type)) {
      st$info[[v]]$type <- "num"
    }
    if (identical(st$info[[v]]$type, "char") && is.na(st$info[[v]]$len)) st$info[[v]]$len <- 8L
  }
  for (v in names(st$formats)) {
    f <- st$formats[[v]]
    t <- st$info[[v]]$type
    if (is.null(f) || is.null(t)) {
      next
    }
    if (t == "char" && !f$char) {
      abort_syntax(
        paste0("The format $", toupper(f$name), " was not found or could not be loaded"),
        step$line
      )
    }
    if (t == "num" && f$char) {
      abort_syntax(
        paste0(
          "The character format ",
          f$text,
          " cannot be used with numeric variable ",
          toupper(v)
        ),
        step$line
      )
    }
  }
  st$info <- info_as_list(st$info, st$order)
  an <- as.list(st)
  an$stmts <- stmts
  an$stmts <- array_const_resolve_stmts(an$stmts, an$arrays) %||% an$stmts
  an$stmts <- array_mark_reads_stmts(an$stmts, an$arrays) %||% an$stmts
  an$step <- step
  # the declarative slots: WHERE, KEEP/DROP/RENAME, the output data sets
  an$dsir <- dsir_slots(an)
  # classify_step() still checks the step (errors) and builds the L2 plans;
  # the level comes from the facts of the control-flow graph. classify_step()
  # decides where they do not (dsir_level() NA) and where the facts allow L2
  # but classify_step() has no plan for the L2 generator
  cls <- classify_step(an)
  an$sum_plan <- cls$sum_plan
  an$skip_top <- cls$skip_top
  an$output_pattern <- cls$output_pattern
  an$carry_plan <- cls$carry_plan
  an$recur_plan <- cls$recur_plan
  if (level == "L3") {
    an$level <- "L3"
    an$reasons <- "forced L3"
    return(an)
  }
  # literal assignments before the read run right after it in the vectorised
  # form (see before_read_move()); kept only when that makes the step L1/L2
  mv <- before_read_move(an)$stmts
  lv <- NULL
  if (!is.null(mv)) {
    an2 <- an
    an2$stmts <- mv
    an2$dsir <- dsir_slots(an2)
    cls2 <- classify_step(an2)
    an2$recur_plan <- cls2$recur_plan
    lv2 <- dsir_level(an2)
    if (!identical(cls2$level, "L3") && !identical(lv2$level, "L3")) {
      an <- an2
      cls <- cls2
      an$sum_plan <- cls$sum_plan
      an$skip_top <- cls$skip_top
      an$output_pattern <- cls$output_pattern
      an$carry_plan <- cls$carry_plan
      # (the plans set above are not read by the lowering, the facts or the
      # level: the level of the moved form stands)
      lv <- lv2
    }
  }
  lv <- lv %||% dsir_level(an)
  # a DOW loop (do until (last.g); set; by; ...; end;) as the flat step of
  # dow_flatten(), and small DO loops with constant bounds unrolled
  # (unroll_loops()): each kept only when it makes the step L1/L2
  try_form <- function(an3, why) {
    an3$stmts <- array_mark_reads_stmts(an3$stmts, an3$arrays) %||% an3$stmts
    an3$dsir <- dsir_slots(an3)
    cls3 <- classify_step(an3)
    an3$sum_plan <- cls3$sum_plan
    an3$skip_top <- cls3$skip_top
    an3$output_pattern <- cls3$output_pattern
    an3$carry_plan <- cls3$carry_plan
    an3$recur_plan <- cls3$recur_plan
    lv3 <- dsir_level(an3)
    if (!(cls3$level %in% c("L1", "L2") && lv3$level %in% c("L1", "L2"))) {
      return(NULL)
    }
    cls3$reasons <- c(cls3$reasons, why)
    lv3$reasons <- c(lv3$reasons, why)
    list(an = an3, cls = cls3, lv = lv3)
  }
  if (identical(lv$level, "L3") || identical(cls$level, "L3")) {
    alt <- NULL
    fl <- dow_flatten(an)
    if (!is.null(fl)) {
      fl$stmts <- array_const_resolve_stmts(fl$stmts, fl$arrays) %||% fl$stmts
      alt <- try_form(fl, "DOW loop as one row per BY group")
    }
    un <- if (is.null(alt)) unroll_loops(an)
    if (!is.null(un)) {
      un <- array_const_resolve_stmts(un, an$arrays) %||% un
      an3 <- an
      an3$stmts <- un
      an3$unrolled <- TRUE
      alt <- try_form(an3, "DO loops with constant bounds unrolled")
    }
    sp <- if (is.null(alt)) split_if_do(an)
    if (!is.null(sp)) {
      an3 <- an
      an3$stmts <- sp
      alt <- try_form(an3, "IF-THEN DO blocks of assignments as one IF per assignment")
    }
    hl <- if (is.null(alt)) hash_lookup_form(an)
    if (!is.null(hl)) {
      alt <- try_form(hl, "read-only hash look-ups as keyed matches")
      sp <- if (is.null(alt)) split_if_do(hl)
      if (!is.null(sp)) {
        hl$stmts <- sp
        alt <- try_form(
          hl,
          c(
            "read-only hash look-ups as keyed matches",
            "IF-THEN DO blocks of assignments as one IF per assignment"
          )
        )
      }
    }
    # RETURN as the ELSE branch of the rest of the step (return_as_else())
    rt <- if (is.null(alt)) return_as_else(an)
    if (!is.null(rt)) {
      an3 <- an
      an3$stmts <- rt
      why <- "RETURN as the ELSE branch of the rest of the step"
      alt <- try_form(an3, why)
      sp <- if (is.null(alt)) split_if_do(an3)
      if (!is.null(sp)) {
        an3$stmts <- sp
        alt <- try_form(
          an3,
          c(why, "IF-THEN DO blocks of assignments as one IF per assignment")
        )
      }
    }
    if (!is.null(alt)) {
      an <- alt$an
      cls <- alt$cls
      lv <- alt$lv
    }
  }
  # where both give the same level the reasons of classify_step() stay (the
  # header of the generated code does not change)
  if (
    is.na(lv$level) ||
      identical(lv$level, cls$level) ||
      (lv$level == "L2" && !identical(cls$level, "L2"))
  ) {
    # the fallback: classify_step() must have decided a level
    if (
      !(is.character(cls$level) && length(cls$level) == 1L && cls$level %in% c("L1", "L2", "L3"))
    ) {
      rlang::abort(
        paste0(
          "sas_analyze(): classify_step() gave no valid level (",
          paste(format(cls$level), collapse = ", "),
          ")."
        ),
        .internal = TRUE
      )
    }
    lv <- cls
  }
  # an undecided level (NA) never reaches the reasons or the generated code
  if (!lv$level %in% c("L1", "L2", "L3") || anyNA(lv$reasons)) {
    rlang::abort("sas_analyze(): no level decided for the step.", .internal = TRUE)
  }
  # L1: no value is carried across rows, every assignment is a plain one
  if (lv$level == "L1") {
    an$carry_plan <- list()
  }
  an$level <- lv$level
  an$reasons <- lv$reasons
  an
}

# The BY statements of a step: `of[[k]]` the one of the k-th SET or MERGE
# statement in program order (NULL without one), `all` all of them. A BY
# statement before the first SET or MERGE belongs to it when the step has only
# one. Several BY statements must name the same variables, and a BY statement
# in an IF or SELECT statement is not supported (fail loud).
reader_by_specs <- function(stmts) {
  of <- list()
  all <- list()
  n <- 0L
  n_ds <- 0L
  early <- NULL
  # pre-order on an explicit stack; `cond`: inside a block of IF or SELECT
  stack <- rev(lapply(stmts, function(s) list(s, FALSE)))
  top <- length(stack)
  while (top > 0L) {
    s <- stack[[top]][[1L]]
    cond <- stack[[top]][[2L]]
    stack[top] <- list(NULL)
    top <- top - 1L
    if (cond && identical(s$stmt, "by")) {
      abort_unsupported("a BY statement inside a block of an IF or SELECT statement", s$line)
    }
    if (s$stmt %in% c("set", "merge", "update")) {
      n <- n + 1L
      n_ds <- n_ds + 1L
    } else if (identical(s$stmt, "by")) {
      all[[length(all) + 1L]] <- s
      if (n == 0L) {
        early <- s
      } else {
        if (length(of) >= n && !is.null(of[[n]])) {
          abort_unsupported("more than one BY statement for one SET or MERGE statement", s$line)
        }
        of[n] <- list(s)
      }
    }
    ch <- stmt_children(s)
    k <- length(ch)
    if (k) {
      sub <- cond || s$stmt %in% c("if", "select")
      if (top + k > length(stack)) {
        length(stack) <- 2L * (top + k)
      }
      stack[top + seq_len(k)] <- rev(lapply(ch, function(x) list(x, sub)))
      top <- top + k
    }
  }
  if (!is.null(early)) {
    if (n_ds == 0L) {
      abort_syntax("BY statement requires SET or MERGE", early$line)
    }
    if (n_ds > 1L) {
      abort_unsupported(
        "a BY statement before the first of several SET or MERGE statements",
        early$line
      )
    }
    if (length(of) >= 1L && !is.null(of[[1]])) {
      abort_unsupported("more than one BY statement for one SET or MERGE statement", all[[2]]$line)
    }
    of[1] <- list(early)
  }
  if (length(all) > 1L) {
    same <- vapply(
      all[-1],
      function(b) identical(b$vars, all[[1]]$vars) && identical(b$descending, all[[1]]$descending),
      NA
    )
    if (!all(same)) {
      abort_unsupported(
        "BY statements with different variables in one step",
        all[[which(!same)[1] + 1L]]$line
      )
    }
  }
  list(of = of, all = all)
}

# The data set of DATASET: 'name(options)' of DECLARE HASH: the reader entry
# of a SET statement that reads it (an_reader(), on a state of its own: the
# variables it reads are not variables of the step). Data set options KEEP=,
# DROP=, RENAME=, WHERE=, FIRSTOBS= and OBS= apply in the order of SET; any
# other option, a permanent data set and an error in the options (a hash
# initialization ERROR when DEFINEDONE loads the data set) fail loud.
an_hash_dataset <- function(text, st, line) {
  bad <- function(why) {
    abort_unsupported(paste0("DATASET: '", text, "' (", why, ")"), line)
  }
  toks <- tryCatch(sas_lex(text), error = function(e) NULL)
  if (is.null(toks) || !nrow(toks) || toks$type[1] != "name") {
    bad("not a data set name with data set options")
  }
  p <- new_parser(toks)
  ref <- tryCatch(parse_ds_ref(p, "input"), error = function(e) NULL)
  if (is.null(ref) || !at_eof(p)) {
    bad("not a data set name with data set options")
  }
  if (!is.null(ref$libref)) {
    bad("a data set of a permanent library")
  }
  other <- setdiff(names(ref$options), c("keep", "drop", "rename", "where", "firstobs", "obs"))
  if (length(other)) {
    bad(paste0("data set option ", toupper(other[1]), "="))
  }
  if (is.null(st$meta[[ref$name]])) {
    bad("not a WORK data set of the program")
  }
  ref$line <- line
  rd <- tryCatch(
    an_reader(list(stmt = "set", datasets = list(ref), line = line), new_state(st$meta)),
    sasonr_unsupported = function(e) stop(e),
    error = function(e) NULL
  )
  if (is.null(rd)) {
    bad("an error in its data set options")
  }
  rd$datasets[[1]]
}

# What the analysis knows of a hash object from the constant arguments of its
# methods (`st$obj_def`): the key and data variables; OUTPUT(DATASET:) makes a
# data set of the step (`st$hash_outputs`) whose variables are the data
# variables (the keys without DEFINEDATA).
an_hash_method <- function(e, st) {
  def <- st$obj_def[[e$obj]] %||% list(keys = character(), data = character(), dataset = NULL)
  strs <- function() {
    v <- vapply(
      e$args,
      function(a) {
        if (is.null(a$tag) && identical(a$value$node, "str")) {
          tolower(trimws(a$value$value))
        } else {
          NA_character_
        }
      },
      ""
    )
    if (anyNA(v)) NULL else v
  }
  if (e$method == "definekey") {
    def$keys <- c(def$keys, strs() %||% NA_character_)
  }
  if (e$method == "definedata") {
    all_yes <- length(e$args) == 1L && identical(e$args[[1]]$tag, "all")
    def$data <- c(
      def$data,
      if (all_yes && !is.null(def$dataset)) {
        def$vars %||% st$meta[[def$dataset]]@names
      } else {
        strs() %||% NA_character_
      }
    )
  }
  st$obj_def[[e$obj]] <- def
  if (e$method == "output") {
    a <- e$args
    if (
      length(a) != 1L ||
        !identical(a[[1]]$tag, "dataset") ||
        !identical(a[[1]]$value$node, "str") ||
        !grepl("^[A-Za-z_][A-Za-z0-9_]*$", trimws(a[[1]]$value$value))
    ) {
      abort_unsupported("OUTPUT(DATASET:) other than a quoted WORK data set name", e$line)
    }
    vars <- if (length(def$data)) def$data else def$keys
    if (!length(vars) || anyNA(vars) || any(vapply(vars, function(v) is.null(st$info[[v]]), NA))) {
      abort_unsupported(
        "OUTPUT of a hash object whose data variables are not known when the step is compiled",
        e$line
      )
    }
    ds <- tolower(trimws(a[[1]]$value$value))
    st$hash_outputs[[ds]] <- list(name = ds, obj = e$obj, vars = vars, out_names = vars)
  }
  invisible()
}

# Pre-register FIRST./LAST. vars right after the reader is annotated, from the
# BY statement of that reader (`by`).
register_by_flags <- function(st, by = st$by) {
  if (is.null(by)) {
    return(invisible())
  }
  for (v in by$vars) {
    reg_var(st, paste0("first.", v), "num", kind = "auto", retained = TRUE)
    reg_var(st, paste0("last.", v), "num", kind = "auto", retained = TRUE)
  }
}

# Output data sets --------------------------------------------------------

# `sel`: the combined KEEP, DROP and RENAME statements (`keep`, `drop`,
# `rename`), as dsir_slots() collects them.
output_specs <- function(an, sel) {
  if (an$step$null) {
    return(list())
  }
  data_vars <- an$order[vapply(
    list_lookup(an$info, an$order),
    function(inf) inf$kind == "data",
    logical(1)
  )]
  # A variable that appears only in RETAIN, without an initial value, is not
  # written to the output data set.
  assigned <- unique(stmts_collect(an$stmts, stmt_assigns_own))
  in_arrays <- vctrs::list_unchop(
    lapply(an$arrays, `[[`, "elems"),
    ptype = character(),
    name_spec = rlang::zap()
  )
  inputs <- vctrs::list_unchop(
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
  retain_only <- setdiff(an$retain_only, c(an$uses, assigned, in_arrays, inputs))
  data_vars <- setdiff(data_vars, retain_only)
  tmp <- new_state(list())
  tmp$order <- data_vars
  tmp$info <- an$info[data_vars]
  base <- data_vars
  if (length(sel$keep) > 0) {
    base <- intersect(base, resolve_items(sel$keep, tmp, register = FALSE))
  }
  if (length(sel$drop) > 0) {
    base <- setdiff(base, resolve_items(sel$drop, tmp, register = FALSE))
  }
  # Order of application: DROP/KEEP statements (old names), RENAME statement,
  # then the output data set options DROP=/KEEP= (new names) and RENAME=.
  rename_by <- function(names, ren) {
    hit <- match(names(ren), names)
    names[hit[!is.na(hit)]] <- unname(ren[!is.na(hit)])
    names
  }
  base_names <- rename_by(base, sel$rename)
  # KEEP=/DROP=/RENAME= of each output data set: the output role of the data
  # set option component (a wrong name is a WARNING, a compile note)
  ct <- ct_diag()
  lapply(an$step$outputs, function(o) {
    plan <- ds_out_plan(base_names, o$options, o$name, o$line, rename_rules = TRUE)
    ct$notes <- c(ct$notes, setdiff(plan$warnings, ct$notes))
    list(name = o$name, vars = base[match(plan$vars, base_names)], out_names = plan$names)
  })
}

out_meta <- function(an) {
  outs <- c(an$dsir$slots$outputs, unname(an$hash_outputs))
  if (!length(outs)) {
    return(list())
  }
  # (collected by position and named once: a list grown by name is
  # searched per output)
  res <- vector("list", length(outs))
  nms <- character(length(outs))
  for (k in seq_along(outs)) {
    o <- outs[[k]]
    infos <- list_lookup(an$info, o$vars)
    type <- vapply(infos, function(inf) inf$type %||% "num", "")
    fmts <- list_lookup(an$formats, o$vars)
    disp <- vapply(
      seq_along(o$vars),
      function(i) {
        inf <- infos[[i]]
        v <- o$vars[[i]]
        on <- o$out_names[[i]]
        if (on == v) inf$disp %||% v else on
      },
      ""
    )
    numlen <- list_lookup(an$numlen, o$vars)
    len <- vapply(
      seq_along(o$vars),
      function(i) {
        inf <- infos[[i]]
        if (identical(inf$type, "char")) {
          as.integer(inf$len %||% 8L)
        } else {
          as.integer(numlen[[i]] %||% 8L)
        }
      },
      1L
    )
    infs <- list_lookup(an$informats, o$vars)
    lab_at <- match(o$vars, names(an$labels))
    labs <- lapply(lab_at, function(k) {
      if (!is.na(k)) substr(an$labels[[k]], 1L, 256L) else NULL
    })
    memlabel <- o$options$label %||% ""
    r <- new_descriptor(
      names = o$out_names,
      disp = disp,
      types = type,
      lengths = len,
      formats = fmts,
      informats = infs,
      labels = labs,
      memlabel = memlabel
    )
    attr(r, "sasonr_meta_order") <- c(
      "vars",
      "type",
      "len",
      "formats",
      "disp",
      "labels",
      "informats",
      if (nzchar(memlabel)) "memlabel"
    )
    res[[k]] <- r
    nms[[k]] <- o$name
  }
  # a name given twice keeps its last entry, as assignment by name did, at
  # the place of its first
  keep <- !duplicated(nms, fromLast = TRUE)
  first <- match(nms, nms)
  out <- res[keep]
  names(out) <- nms[keep]
  out[order(first[keep])]
}

# Names of the variables an (unanalysed) expression refers to.
expr_var_names <- function(e) {
  if (!is.list(e)) {
    return(character())
  }
  out <- if (identical(e$node, "var") && is.character(e$name)) e$name else character()
  unique(c(
    out,
    vctrs::list_unchop(lapply(e, expr_var_names), ptype = character(), name_spec = rlang::zap())
  ))
}


# The literal values of an ID variable ------------------------------------

# The literal values of `var` in the data set `ds`, read by the step `at` of
# the program `steps` (parse_program()$steps): list(text = <the display text
# of each value, first-appearance order>, num = <TRUE for a numeric
# variable>) or NULL.
#
# Only one narrow shape is recognised (the WP-12 B design review): `ds` is
# written by ONE DATA step of the program that reads `var` from DATALINES
# list input (no formats, no assignments, no other statements), and between
# that DATA step and `at` there are only PROC SORT steps on `ds` by a subset
# of the BY variables `by` (a stable sort: the input order is kept within a
# group).  Anything else -- SET / MERGE / INFILE / another source, a format
# on `var`, an assignment or a function, a missing value, a value that is not
# a plain number or word -- returns NULL (the runtime path is used).
an_literal_values <- function(steps, ds, var, at, by = character()) {
  if (is.null(steps) || !length(steps) || at < 2L) {
    return(NULL)
  }
  norm <- function(x) sub("^work\\.", "", tolower(x))
  ds <- norm(ds)
  var <- tolower(var)
  by <- tolower(by)
  # the step that reads `ds`: the data set options or a WHERE statement would
  # change the rows the TRANSPOSE sees (NULL: the runtime path)
  rd <- steps[[at]]
  if (!identical(rd$type, "proc")) {
    return(NULL)
  }
  if (length(rd$options$data$options %||% list()) > 0L) {
    return(NULL)
  }
  for (st in rd$stmts) {
    if (identical(st$stmt, "where")) {
      return(NULL)
    }
  }
  k0 <- NA_integer_
  for (k in seq_len(at - 1L)) {
    s <- steps[[k]]
    if (identical(s$type, "data")) {
      if (any(vapply(s$outputs, function(o) norm(o$name) == ds, TRUE))) {
        if (!is.na(k0)) {
          return(NULL)
        }
        k0 <- k
      }
      next
    }
    if (identical(s$type, "proc") && identical(tolower(s$name), "sort")) {
      # data set options, a WHERE statement or any sort option other than
      # DATA= / OUT= (NODUPKEY, NODUP, ...) change the rows: NULL
      if (length(s$options$data$options %||% list()) > 0L) {
        return(NULL)
      }
      if (length(s$options$out$options %||% list()) > 0L) {
        return(NULL)
      }
      if (length(setdiff(names(s$options), c("data", "out"))) > 0L) {
        return(NULL)
      }
      for (st in s$stmts) {
        if (!identical(st$stmt, "by")) {
          return(NULL)
        }
      }
      din <- if (!is.null(s$options$data)) norm(s$options$data$name) else ""
      outn <- if (!is.null(s$options$out)) norm(s$options$out$name) else din
      if (outn == ds && din == ds) {
        # a sort of `ds` itself: only by a subset of the BY variables (its
        # groups stay in the same order and the rows within a group keep
        # their input order)
        # every statement is a BY here (checked above)
        bys <- tolower(unlist(lapply(s$stmts, function(st) st$vars), use.names = FALSE)) %||%
          character()
        if (!length(bys) || !all(bys %in% by)) {
          return(NULL)
        }
      } else if (outn == ds) {
        return(NULL)
      }
      next
    }
    # any other step that writes `ds`
    if (
      identical(s$type, "proc") &&
        !is.null(s$options$out) &&
        norm(s$options$out$name) == ds
    ) {
      return(NULL)
    }
    if (!identical(s$type, "proc") && !identical(s$type, "sql_begin")) {
      return(NULL)
    }
  }
  if (is.na(k0)) {
    return(NULL)
  }
  d <- steps[[k0]]
  stmts <- d$stmts
  kinds <- vapply(stmts, function(st) st$stmt %||% "", "")
  if (!all(kinds %in% c("input", "datalines"))) {
    return(NULL)
  }
  inps <- stmts[kinds == "input"]
  dls <- stmts[kinds == "datalines"]
  if (length(inps) != 1L || length(dls) != 1L) {
    return(NULL)
  }
  items <- inps[[1L]]$items
  if (!length(items)) {
    return(NULL)
  }
  plain <- vapply(
    items,
    function(it) {
      identical(it$k, "var") &&
        identical(it$mode, "list") &&
        is.null(it$fmt) &&
        !isTRUE(it$amp) &&
        !isTRUE(it$colon) &&
        !isTRUE(it$tilde)
    },
    TRUE
  )
  if (!all(plain)) {
    return(NULL)
  }
  nms <- tolower(vapply(items, function(it) it$name, ""))
  if (anyDuplicated(nms)) {
    return(NULL)
  }
  pos <- match(var, nms)
  if (is.na(pos)) {
    return(NULL)
  }
  is_chr <- isTRUE(items[[pos]]$char)
  lines <- dls[[1L]]$lines
  if (!length(lines)) {
    return(NULL)
  }
  fields <- lapply(lines, function(ln) {
    f <- strsplit(trimws(ln), "[[:space:]]+")[[1L]]
    if (length(f) != length(items) || !nzchar(f[pos])) NULL else f
  })
  if (any(vapply(fields, is.null, TRUE))) {
    return(NULL)
  }
  val <- vapply(
    fields,
    function(f) {
      if (is_chr) {
        f[pos]
      } else {
        x <- suppressWarnings(as.numeric(f[pos]))
        if (is.na(x)) NA_character_ else as.character(x)
      }
    },
    ""
  )
  if (anyNA(val)) {
    return(NULL)
  }
  # a duplicate ID value within a BY group (the whole table without BY):
  # without LET a duplicate ID value is an ERROR and the step stops (no output columns), with
  # LET it keeps one value - no plan either way (the runtime path)
  key <- if (length(by) > 0L) {
    bipos <- match(by, nms)
    if (anyNA(bipos)) {
      return(NULL)
    }
    do.call(
      paste,
      c(
        lapply(bipos, function(p) vapply(fields, function(f) f[p], "")),
        list(sep = "\r")
      )
    )
  } else {
    rep("", length(fields))
  }
  if (any(vapply(split(val, key), function(v) anyDuplicated(v) > 0L, TRUE))) {
    return(NULL)
  }
  list(text = unique(val), num = !is_chr)
}
