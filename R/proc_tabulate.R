# PROC TABULATE: parser, TABLE expression IR and the checks of a step.
#
# The step is parsed into
#   list(type = "proc", name = "tabulate", line, options, stmts, titles, unsupported)
# where `unsupported` holds every feature outside the implemented scope (each
# list(msg, line)); tab_step_spec() reports them together (sas_check()
# lists each one).  A TABLE statement is parsed into an AST:
#   concat(items = <cross>...)  blank-separated elements (concatenation)
#   cross(items = <factor>...)  `*`-separated factors (crossing)
#   factor: elem(name, text, label, denom, line, col) | paren(inner = concat) | fmt(fmt)
# and normalised into the table IR (tab_table_ir()):
#   list(dims = list(page, row, col), box, misstext, line)
# where each dimension is a tree (NULL when absent): a list of sibling nodes
#   node = list(kind = "class" | "var" | "all" | "stat" | "unknown", name, text,
#               label (NA: default, "": none), format (NULL or a parsed format),
#               children = <tree>, line, col)
# `(A B)*C` becomes `A*C B*C`; `A*(B C)` stays A with children B and C; equal
# siblings are kept apart; an F= factor sets the format of the leaves of its
# crossing.  A root-to-leaf path of a tree is a term; a cell is one term of
# each present dimension.
#
# The computation is in proc_tabulate_compute.R; the output is not
# implemented: a step that passes every check fails loud.

# T1 statistics (the table cells): N NMISS SUM MEAN STD/STDDEV MIN MAX RANGE
# MEDIAN P50 PCTN PCTSUM.
tab_stats_supported <- c(
  "n",
  "nmiss",
  "sum",
  "mean",
  "std",
  "stddev",
  "min",
  "max",
  "range",
  "median",
  "p50",
  "pctn",
  "pctsum"
)
tab_stats_pct_denom <- c(
  "colpctn",
  "rowpctn",
  "reppctn",
  "pagepctn",
  "colpctsum",
  "rowpctsum",
  "reppctsum",
  "pagepctsum"
)
tab_stat_keywords <- unique(c(
  means_stat_names,
  names(means_stat_alias),
  "pctn",
  "pctsum",
  tab_stats_pct_denom
))
# names that a CLASS or VAR variable shadows (WARNING "conflicts with the keyword")
tab_keywords <- c("all", tab_stat_keywords)

# Spelling of a statistic in the nesting path of an ERROR (MEAN and SUM).
tab_path_stat <- c(mean = "Mean", sum = "Sum")

# Parser ------------------------------------------------------------------------

parse_proc_tabulate <- function(p, line) {
  advance(p)
  # features outside the implemented scope, failed loud at translation
  p$tab_uns <- new.env(parent = emptyenv())
  p$tab_uns$list <- list()
  start <- p$pos
  opts <- parse_tabulate_options(p, line, "tabulate")
  # the text of the options (the R call of the step, proc_api.R)
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  body <- proc_parse_body(p, "tabulate", parse_tabulate_stmt)
  list(
    type = "proc",
    name = "tabulate",
    line = line,
    options = opts,
    stmts = body$stmts,
    titles = body$titles,
    unsupported = p$tab_uns$list,
    opt_text = opt_text
  )
}

# The deferred notes of the parser (p$tab_uns, made by the first user).
tab_uns_of <- function(p) {
  if (is.null(p$tab_uns)) {
    p$tab_uns <- new.env(parent = emptyenv())
    p$tab_uns$list <- list()
  }
  p$tab_uns
}

# The options of the PROC TABULATE statement, up to its semicolon.
parse_tabulate_options <- function(p, line, pname) {
  uns <- tab_uns_of(p)
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC TABULATE", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC TABULATE"), line)
    }
    o <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (o == "data") {
        opts$data <- parse_ds_ref(p, "input")
      } else if (o == "classdata") {
        ref <- parse_ds_ref(p, "input")
        if (length(ref$options)) {
          tab_note(uns, "data set options on PROC TABULATE CLASSDATA=", oline)
        }
        opts$classdata <- ref
      } else if (o == "out") {
        ref <- parse_ds_ref(p, "output")
        if (length(ref$options)) {
          tab_note(uns, "data set options on PROC TABULATE OUT=", oline)
        }
        opts$out <- ref$name
      } else if (o == "format") {
        if (!is_format_ahead(p)) {
          tab_skip_value(p)
        } else {
          opts$format <- parse_format(p)
        }
        if (is.null(opts$format)) tab_note(uns, "PROC TABULATE FORMAT= without a format", oline)
      } else if (o == "order") {
        v <- tolower(parse_opt_value(p, o, oline))
        if (v == "unformatted") {
          v <- "internal"
        }
        if (!v %in% c("internal", "formatted", "freq", "data")) {
          tab_note(uns, paste0("PROC TABULATE ORDER=", toupper(v)), oline)
        } else {
          opts$order <- v
        }
      } else {
        tab_skip_value(p)
        tab_note(uns, paste0("PROC TABULATE option ", toupper(o), "="), oline)
      }
      next
    }
    if (o %in% c("missing", "exclusive")) {
      opts[[o]] <- TRUE
    } else {
      tab_note(uns, paste0("PROC TABULATE option ", toupper(o)), oline)
    }
    advance(p)
  }
  opts
}

# One statement of a PROC TABULATE step (proc_parse_body()).
parse_tabulate_stmt <- function(p, kw, sline) {
  uns <- tab_uns_of(p)
  switch(
    kw,
    class = parse_tabulate_class(p, uns),
    var = {
      s <- parse_items_stmt_opts(p, "var", uns)
      s
    },
    table = ,
    tables = parse_tabulate_table(p, uns),
    keylabel = parse_tabulate_keylabel(p, uns),
    where = parse_where(p),
    by = {
      b <- parse_by(p)
      if (any(b$descending)) {
        tab_note(uns, "BY DESCENDING in PROC TABULATE", sline)
      }
      b
    },
    format = parse_format_stmt(p),
    label = parse_label(p),
    {
      tab_note(uns, paste0("PROC TABULATE statement ", toupper(tk_val(p))), sline)
      tab_skip_stmt(p)
      NULL
    }
  )
}

tab_note <- function(uns, msg, line) {
  env_append(uns, "list", list(msg = msg, line = line))
  invisible()
}

# Skip to the end of the statement (past its semicolon).
tab_skip_stmt <- function(p) {
  while (!at_eof(p) && tk_type(p) != "semi") {
    advance(p)
  }
  if (!at_eof(p)) {
    advance(p)
  }
  invisible()
}

# Skip one option value: a token, or a bracketed group ({...}, [...], (...)).
tab_skip_value <- function(p) {
  if (tk_type(p) %in% c("lbrace", "lparen")) {
    depth <- 0L
    repeat {
      if (at_eof(p)) {
        break
      }
      t <- tk_type(p)
      if (t %in% c("lbrace", "lparen")) {
        depth <- depth + 1L
      }
      if (t %in% c("rbrace", "rparen")) {
        depth <- depth - 1L
      }
      advance(p)
      if (depth == 0L) break
    }
  } else if (!tk_type(p) %in% c("semi", "eof")) {
    advance(p)
  }
  invisible()
}

# VAR var ... [/ options];
parse_items_stmt_opts <- function(p, what, uns) {
  line <- tk_line(p)
  advance(p)
  items <- list()
  n <- 0L
  while (tk_type(p) == "name") {
    items[[n <- n + 1L]] <- tab_varlist_item(p)
  }
  if (is_op(p, "/")) {
    tab_note(uns, paste0(toupper(what), " statement options"), line)
    tab_skip_stmt(p)
    return(list(stmt = what, items = items, line = line))
  }
  expect_semi(p, toupper(what))
  list(stmt = what, items = items, line = line)
}

# A variable list item that keeps the spelling of a single name.
tab_varlist_item <- function(p) {
  text <- tk_val(p)
  it <- parse_varlist_item(p)
  if (identical(it$kind, "name")) {
    it$text <- text
  }
  it
}

parse_tabulate_class <- function(p, uns) {
  line <- tk_line(p)
  advance(p)
  items <- list()
  n <- 0L
  while (tk_type(p) == "name") {
    items[[n <- n + 1L]] <- tab_varlist_item(p)
  }
  o <- list()
  if (is_op(p, "/")) {
    advance(p)
    while (tk_type(p) == "name") {
      k <- tk_low(p)
      if (is_op(p, "=", 1L)) {
        advance(p, 2L)
        if (k == "order") {
          v <- tolower(parse_opt_value(p, k, line))
          if (v == "unformatted") {
            v <- "internal"
          }
          if (!v %in% c("internal", "formatted", "freq", "data")) {
            tab_note(uns, paste0("CLASS option ORDER=", toupper(v)), line)
          } else {
            o$order <- v
          }
        } else {
          tab_skip_value(p)
          tab_note(uns, paste0("CLASS option ", toupper(k), "="), line)
        }
        next
      }
      if (k %in% c("missing", "descending", "ascending", "preloadfmt")) {
        o[[k]] <- TRUE
      } else {
        tab_note(uns, paste0("CLASS option ", toupper(k)), line)
      }
      advance(p)
    }
  }
  if (tk_type(p) != "semi") {
    tab_note(uns, "a CLASS statement that does not parse", line)
    tab_skip_stmt(p)
  } else {
    advance(p)
  }
  list(stmt = "class", items = items, opts = o, line = line)
}

# KEYLABEL keyword='text' ...;
parse_tabulate_keylabel <- function(p, uns) {
  line <- tk_line(p)
  advance(p)
  labels <- character()
  while (tk_type(p) == "name" && is_op(p, "=", 1L) && tk_type(p, 2L) %in% c("str", "str_macro")) {
    labels[tk_low(p)] <- tk_val(p, 2L)
    advance(p, 3L)
  }
  if (tk_type(p) != "semi") {
    tab_note(uns, "a KEYLABEL statement that does not parse", line)
    tab_skip_stmt(p)
  } else {
    advance(p)
  }
  bad <- setdiff(names(labels), tab_keywords)
  for (b in bad) {
    tab_note(uns, paste0("KEYLABEL for ", toupper(b)), line)
  }
  list(stmt = "keylabel", labels = labels, line = line)
}

# TABLE [[page,] row,] column [/ options];
parse_tabulate_table <- function(p, uns) {
  line <- tk_line(p)
  advance(p)
  bad <- function() {
    tab_note(uns, "a TABLE statement that does not parse", line)
    tab_skip_stmt(p)
    list(stmt = "table", dims = list(), box = NULL, misstext = NULL, line = line, failed = TRUE)
  }
  res <- tryCatch(
    {
      dims <- list(tab_parse_concat(p, uns))
      n <- 1L
      while (tk_type(p) == "comma") {
        advance(p)
        dims[[n <- n + 1L]] <- tab_parse_concat(p, uns)
      }
      dims
    },
    tab_parse_error = function(e) NULL
  )
  if (is.null(res)) {
    return(bad())
  }
  if (length(res) > 3L) {
    tab_note(uns, "a TABLE statement with more than three dimensions", line)
  }
  box <- NULL
  misstext <- NULL
  printmiss <- FALSE
  if (is_op(p, "/")) {
    advance(p)
    while (tk_type(p) == "name") {
      k <- tk_low(p)
      oline <- tk_line(p)
      if (!is_op(p, "=", 1L)) {
        if (k == "printmiss") {
          printmiss <- TRUE
        } else {
          tab_note(uns, paste0("TABLE option ", toupper(k)), oline)
        }
        advance(p)
        next
      }
      advance(p, 2L)
      if (k == "box" && tk_type(p) %in% c("str", "str_macro")) {
        box <- list(kind = "text", value = tk_val(p))
        advance(p)
      } else if (k == "box" && tk_type(p) == "name" && tk_low(p) != "_page_") {
        box <- list(kind = "var", value = tk_low(p))
        advance(p)
      } else if (k == "misstext" && tk_type(p) %in% c("str", "str_macro")) {
        misstext <- tk_val(p)
        advance(p)
      } else {
        what <- if (k == "box" && is_kw(p, "_page_")) {
          "TABLE option BOX=_PAGE_"
        } else {
          paste0("TABLE option ", toupper(k), "=")
        }
        tab_skip_value(p)
        tab_note(uns, what, oline)
      }
    }
  }
  if (tk_type(p) != "semi") {
    return(bad())
  }
  advance(p)
  list(
    stmt = "table",
    dims = res,
    box = box,
    misstext = misstext,
    printmiss = printmiss,
    line = line
  )
}

tab_parse_fail <- function() {
  rlang::abort("TABLE statement does not parse", class = "tab_parse_error")
}

tab_starts_factor <- function(p) {
  tk_type(p) %in% c("name", "lparen", "lbrace")
}

tab_parse_concat <- function(p, uns) {
  items <- list()
  n <- 0L
  while (tab_starts_factor(p)) {
    items[[n <- n + 1L]] <- tab_parse_cross(p, uns)
  }
  if (!length(items)) {
    tab_parse_fail()
  }
  list(node = "concat", items = items)
}

tab_parse_cross <- function(p, uns) {
  items <- list(tab_parse_factor(p, uns))
  n <- 1L
  while (is_op(p, "*")) {
    advance(p)
    items[[n <- n + 1L]] <- tab_parse_factor(p, uns)
  }
  list(node = "cross", items = items)
}

tab_parse_factor <- function(p, uns) {
  line <- tk_line(p)
  col <- tk_col(p)
  if (tk_type(p) == "lbrace") {
    # *[STYLE=...] / *{STYLE=...}
    tab_note(uns, "STYLE= on a TABLE element", line)
    tab_skip_value(p)
    return(list(node = "style", line = line, col = col))
  }
  if (tk_type(p) == "lparen") {
    advance(p)
    inner <- tab_parse_concat(p, uns)
    if (tk_type(p) != "rparen") {
      tab_parse_fail()
    }
    advance(p)
    return(list(node = "paren", inner = inner, line = line, col = col))
  }
  if (tk_type(p) != "name") {
    tab_parse_fail()
  }
  low <- tk_low(p)
  if (low %in% c("f", "format") && is_op(p, "=", 1L)) {
    pos <- p$pos
    advance(p, 2L)
    if (is_format_ahead(p)) {
      return(list(node = "fmt", fmt = parse_format(p), line = line, col = col))
    }
    p$pos <- pos
  }
  if (low %in% c("style", "s") && is_op(p, "=", 1L) && tk_type(p, 2L) == "lbrace") {
    advance(p, 2L)
    tab_note(uns, "STYLE= on a TABLE element", line)
    tab_skip_value(p)
    return(list(node = "style", line = line, col = col))
  }
  # a numbered range list as the whole content of parentheses, `(v1-v30)`:
  # the concatenation of its variables
  if (
    is_op(p, "-", 1L) &&
      tk_type(p, 2L) == "name" &&
      tk_type(p, -1L) == "lparen" &&
      tk_type(p, 3L) == "rparen"
  ) {
    a <- regmatches(tk_val(p), regexec("^(.*?)([0-9]+)$", tk_val(p)))[[1]]
    b <- regmatches(tk_val(p, 2L), regexec("^(.*?)([0-9]+)$", tk_val(p, 2L)))[[1]]
    if (
      length(a) == 3L &&
        length(b) == 3L &&
        tolower(a[2]) == tolower(b[2]) &&
        nzchar(a[2]) &&
        as.integer(a[3]) <= as.integer(b[3])
    ) {
      ks <- seq.int(as.integer(a[3]), as.integer(b[3]))
      advance(p, 3L)
      items <- lapply(ks, function(k) {
        list(
          node = "cross",
          items = list(
            list(
              node = "elem",
              name = tolower(paste0(a[2], k)),
              text = paste0(a[2], k),
              label = NA_character_,
              denom = NULL,
              line = line,
              col = col
            )
          )
        )
      })
      return(list(
        node = "paren",
        inner = list(node = "concat", items = items),
        line = line,
        col = col
      ))
    }
  }
  if ((is_op(p, ":", 1L) && tk_adjacent(p, 0L, 1L)) || is_op(p, "-", 1L)) {
    tab_note(uns, "a variable list in a TABLE statement", line)
    advance(p)
    while (is_op(p, c(":", "-"))) {
      advance(p)
    }
    if (tk_type(p) == "name" && is_op(p, "-", -1L)) {
      advance(p)
    }
    return(list(node = "style", line = line, col = col))
  }
  el <- list(
    node = "elem",
    name = low,
    text = tk_val(p),
    label = NA_character_,
    denom = NULL,
    line = line,
    col = col
  )
  advance(p)
  if (is_op(p, "<")) {
    advance(p)
    el$denom <- tab_parse_concat(p, uns)
    if (!is_op(p, ">")) {
      tab_parse_fail()
    }
    advance(p)
  }
  if (is_op(p, "=") && tk_type(p, 1L) %in% c("str", "str_macro")) {
    el$label <- tk_val(p, 1L)
    advance(p, 2L)
  }
  el
}

# IR --------------------------------------------------------------------------------

# Declared CLASS and VAR variables of a step: names (lower case) and their
# spelling; a second CLASS declaration of a variable is ignored (WARNING), so
# the options of its first CLASS statement apply.  `dup` the spellings of the
# repeats in statement order, `dup_same` a repeat inside a CLASS statement that
# already declares the variable.
tab_declared <- function(step) {
  class <- character()
  class_text <- character()
  class_opts <- list()
  # hashed sets: declared class / analysis names, "j:name" per CLASS statement
  class_seen <- new.env(hash = TRUE, parent = emptyenv())
  class_in_stmt <- new.env(hash = TRUE, parent = emptyenv())
  var_seen <- new.env(hash = TRUE, parent = emptyenv())
  n_class <- 0L
  n_dup <- 0L
  n_vars <- 0L
  dup <- character()
  dup_same <- FALSE
  vars <- character()
  var_text <- character()
  var_line <- NA_integer_
  item_names <- function(items) {
    # names and numbered ranges (v1-v30; the names keep the spelling of the first one)
    ok <- vapply(items, function(it) it$kind %in% c("name", "range"), logical(1))
    # one piece per item, combined once
    nm <- vector("list", sum(ok))
    tx <- vector("list", sum(ok))
    k <- 0L
    for (it in items[ok]) {
      k <- k + 1L
      if (identical(it$kind, "name")) {
        nm[[k]] <- it$name
        tx[[k]] <- it$text %||% it$name
      } else {
        r <- expand_numbered_range(it$from, it$to, step$line)
        base <- if (is.null(it$text)) NULL else split_trailing_digits(it$text)$base
        nm[[k]] <- r
        tx[[k]] <- if (is.null(base)) r else paste0(base, substring(r, nchar(base) + 1L))
      }
    }
    list(ok = all(ok), names = c(character(), unlist(nm)), text = c(character(), unlist(tx)))
  }
  lists <- FALSE
  for (j in seq_along(step$stmts)) {
    s <- step$stmts[[j]]
    if (identical(s$stmt, "class")) {
      it <- item_names(s$items)
      if (!it$ok) {
        lists <- TRUE
      }
      for (k in seq_along(it$names)) {
        v <- it$names[k]
        in_stmt <- paste0(j, ":", v)
        if (!is.null(class_seen[[v]])) {
          dup[[n_dup <- n_dup + 1L]] <- it$text[k]
          if (!is.null(class_in_stmt[[in_stmt]])) {
            dup_same <- TRUE
          }
          class_in_stmt[[in_stmt]] <- TRUE
          next
        }
        class_seen[[v]] <- TRUE
        class[[n_class <- n_class + 1L]] <- v
        class_text[v] <- it$text[k]
        class_opts[[v]] <- s$opts
        class_in_stmt[[in_stmt]] <- TRUE
      }
    } else if (identical(s$stmt, "var")) {
      it <- item_names(s$items)
      if (!it$ok) {
        lists <- TRUE
      }
      if (is.na(var_line)) {
        var_line <- s$line
      }
      for (k in seq_along(it$names)) {
        v <- it$names[k]
        if (!is.null(var_seen[[v]])) {
          next
        }
        var_seen[[v]] <- TRUE
        vars[[n_vars <- n_vars + 1L]] <- v
        var_text[v] <- it$text[k]
      }
    }
  }
  list(
    class = class,
    class_text = class_text,
    class_opts = class_opts,
    dup = dup,
    dup_same = dup_same,
    vars = vars,
    var_text = var_text,
    var_line = var_line,
    lists = lists
  )
}

tab_elem_kind <- function(name, decl) {
  if (name %in% decl$class) {
    return("class")
  }
  if (name %in% decl$vars) {
    return("var")
  }
  if (name == "all") {
    return("all")
  }
  if (name %in% tab_stat_keywords) {
    return("stat")
  }
  "unknown"
}

# The IR of one TABLE statement (see the header of this file).
tab_table_ir <- function(stmt, decl) {
  dims <- lapply(stmt$dims, tab_tree_concat, decl = decl)
  k <- length(dims)
  get <- function(i) if (i >= 1L && i <= k) dims[[i]] else NULL
  list(
    dims = list(page = if (k == 3L) get(1L), row = if (k >= 2L) get(k - 1L), col = get(k)),
    box = stmt$box,
    misstext = stmt$misstext,
    printmiss = isTRUE(stmt$printmiss),
    line = stmt$line
  )
}

tab_tree_concat <- function(concat, decl) {
  tab_flatten(lapply(concat$items, function(it) tab_tree_cross(it$items, decl)))
}

# The elements of a list of lists, in order, as one list (combined once).
tab_flatten <- function(pieces) {
  c(list(), do.call(c, unname(pieces)))
}

tab_tree_cross <- function(factors, decl) {
  fmts <- Filter(function(f) identical(f$node, "fmt"), factors)
  rest <- Filter(function(f) !f$node %in% c("fmt", "style"), factors)
  build <- function(fs) {
    if (!length(fs)) {
      return(list())
    }
    head <- fs[[1]]
    sub <- build(fs[-1])
    if (identical(head$node, "paren")) {
      return(tab_graft(tab_tree_concat(head$inner, decl), sub))
    }
    list(list(
      kind = tab_elem_kind(head$name, decl),
      name = head$name,
      text = head$text,
      label = head$label,
      format = NULL,
      denom = head$denom,
      children = sub,
      line = head$line,
      col = head$col
    ))
  }
  tree <- build(rest)
  if (length(fmts)) {
    tree <- tab_set_format(tree, fmts[[length(fmts)]]$fmt)
  }
  tree
}

# Cross every leaf of `tree` with `sub`; the format of a leaf moves down to
# the leaves of its crossing (an F= covers the cells of its crossing).
tab_graft <- function(tree, sub) {
  lapply(tree, function(n) {
    if (length(n$children)) {
      n$children <- tab_graft(n$children, sub)
    } else if (length(sub)) {
      n$children <- if (is.null(n$format)) sub else tab_set_format(sub, n$format)
      n$format <- NULL
    }
    n
  })
}

# The format of the leaves of a crossing that have none from an inner F=.
tab_set_format <- function(tree, fmt) {
  lapply(tree, function(n) {
    if (length(n$children)) {
      n$children <- tab_set_format(n$children, fmt)
    } else if (is.null(n$format)) {
      n$format <- fmt
    }
    n
  })
}

# Root-to-leaf paths of a tree: a list of terms, each a list of nodes.
tab_terms <- function(tree) {
  pieces <- lapply(tree, function(n) {
    ch <- n$children
    n$children <- NULL
    if (!length(ch)) {
      list(list(n))
    } else {
      lapply(tab_terms(ch), function(t) c(list(n), t))
    }
  })
  tab_flatten(pieces)
}

# Every node of a tree, depth first.
tab_nodes <- function(tree) {
  tab_flatten(lapply(tree, function(n) c(list(n), tab_nodes(n$children))))
}

# Checks ------------------------------------------------------------------------

# Features of the IR outside the implemented scope: list(msg, line) each.
tab_ir_unsupported <- function(ir) {
  out <- list()
  k <- 0L
  for (d in ir$dims) {
    for (n in tab_nodes(d)) {
      if (!identical(n$kind, "stat")) {
        if (!is.null(n$denom)) {
          out[[k <- k + 1L]] <- list(
            msg = "a denominator after a TABLE element that is not PCTN or PCTSUM",
            line = n$line
          )
        }
        next
      }
      if (!is.null(n$denom) && !n$name %in% c("pctn", "pctsum")) {
        out[[k <- k + 1L]] <- list(
          msg = paste0("a ", toupper(n$name), " denominator in a TABLE statement"),
          line = n$line
        )
      } else if (n$name %in% c("reppctsum", "pagepctsum")) {
        # not supported
        out[[k <- k + 1L]] <- list(
          msg = paste0("PROC TABULATE statistic ", toupper(n$name)),
          line = n$line
        )
      } else if (!n$name %in% c(tab_stats_supported, tab_stats_pct_denom)) {
        out[[k <- k + 1L]] <- list(
          msg = paste0("PROC TABULATE statistic ", toupper(n$name)),
          line = n$line
        )
      }
    }
  }
  if (!is.null(ir$box) && identical(ir$box$kind, "var")) {
    out[[k <- k + 1L]] <- list(msg = "TABLE option BOX= with a variable name", line = ir$line)
  }
  out
}

# The cells of a table IR with their elements (page, row, column order) and
# the index of the column term.
tab_cells <- function(ir) {
  pick <- function(tree) if (is.null(tree)) list(list()) else tab_terms(tree)
  pg <- pick(ir$dims$page)
  rw <- pick(ir$dims$row)
  cl <- pick(ir$dims$col)
  out <- vector("list", length(pg) * length(rw) * length(cl))
  k <- 0L
  for (a in pg) {
    for (b in rw) {
      for (j in seq_along(cl)) {
        out[[k <- k + 1L]] <- list(elems = c(a, b, cl[[j]]), col = j)
      }
    }
  }
  out
}

# Family N violations of one cell: character vector of kinds.
tab_cell_violations <- function(elems) {
  kinds <- vapply(elems, `[[`, "", "kind")
  stats <- vapply(elems[kinds == "stat"], `[[`, "", "name")
  c("analysis", "statistics", "novar")[c(
    sum(kinds == "var") > 1L,
    sum(kinds == "stat") > 1L,
    !any(kinds == "var") && any(!stats %in% c("n", "pctn"))
  )]
}

tab_violation_text <- c(
  analysis = "There are multiple analysis variables associated with a single table cell",
  statistics = "There are multiple statistics associated with a single table cell",
  novar = "Statistic other than N was requested without analysis variable"
)

# The nesting path of a cell in the ERROR text, or NULL when it cannot be
# written exactly (ALL, a label, an F= in the cell; a statistic other than
# MEAN or SUM; a name not written in lower case).
tab_nesting_path <- function(elems, decl) {
  parts <- character(length(elems))
  for (i in seq_along(elems)) {
    n <- elems[[i]]
    if (!is.na(n$label) || !is.null(n$format)) {
      return(NULL)
    }
    if (n$kind %in% c("class", "var")) {
      decl_text <- if (n$kind == "class") decl$class_text[[n$name]] else decl$var_text[[n$name]]
      if (!identical(n$text, n$name) || !identical(decl_text, n$name)) {
        return(NULL)
      }
      parts[i] <- n$name
    } else if (n$kind == "stat") {
      s <- tab_path_stat[n$name]
      if (is.na(s)) {
        return(NULL)
      }
      parts[i] <- unname(s)
    } else {
      return(NULL)
    }
  }
  paste(parts, collapse = " * ")
}

# A class variable crossed with itself somewhere in the table.
tab_crosses_self <- function(ir) {
  for (cell in tab_cells(ir)) {
    cls <- vapply(Filter(function(n) identical(n$kind, "class"), cell$elems), `[[`, "", "name")
    if (anyDuplicated(cls)) return(TRUE)
  }
  FALSE
}

# Raise every unsupported finding at once (sas_check() lists each one).
tab_fail_all <- function(found) {
  conds <- lapply(found, function(f) {
    tryCatch(abort_unsupported(f$msg, f$line), sasonr_unsupported = identity)
  })
  first <- conds[[1]]
  signal_error(
    conditionMessage(first),
    class = c("sasonr_unsupported", "sasonr_error"),
    sas_line = first$sas_line,
    sas_more = conds[-1]
  )
}

# A program ERROR of the step: `lines` the ERROR lines (the first without its
# "ERROR: " prefix in the condition message), `before` the WARNING lines
# written before them.  `at_end`: the ERROR follows the source of the whole
# step (not the line it is about).
tab_abort_error <- function(lines, before, line, at_end = TRUE) {
  msg <- paste0("Runtime error: ", sub("^ERROR: ", "", lines[1]), " (SAS line ", line, ")")
  rlang::abort(
    msg,
    class = c("sasonr_runtime_error", "sasonr_error"),
    sas_line = line,
    sas_also = lines[-1],
    sas_before = before,
    sas_step_end = at_end,
    tab_error = TRUE
  )
}

# Translation -----------------------------------------------------------------------

# (the step itself: translate_proc_form(), proc_form.R)

# The output data sets of a PROC TABULATE computation `spec` as the
# translation knows them (registry `form$outputs`): none.  The OUT= data set
# and the ODS OUTPUT data sets are known when the step has run; the procedure
# writes the NOTE of OUT= itself (tab_compute_out()).
tab_form_outputs <- function(spec) list(names = character(), meta = list(), warnings = character())

# The computation spec of a PROC TABULATE step after the checks (registry
# `form$step_spec`, shared by the translator and the procedure form
# sas_proc_tabulate()): list(spec, inp, reads, warnings) with the WARNING
# lines the step writes when it runs.  `inp` reads DATA= (with its data set
# options and the WHERE statement), `reads$classdata` reads CLASSDATA= on its
# own, after DATA= (its read NOTE; no WHERE, so CLASSDATA= may name the DATA=
# data set); the computation gets its rows as `spec$inputs$classdata`.
tab_step_spec <- function(step, meta, last) {
  decl <- tab_declared(step)
  tables <- Filter(function(s) identical(s$stmt, "table"), step$stmts)
  both <- intersect(decl$class, decl$vars)
  step_found <- list(
    if (decl$lists) {
      list(msg = "a variable list in a CLASS or VAR statement of PROC TABULATE", line = step$line)
    },
    if (!length(tables)) {
      list(msg = "PROC TABULATE without a TABLE statement", line = step$line)
    },
    if (length(both)) {
      list(
        msg = paste0("a variable in both the CLASS and the VAR statement (", toupper(both[1]), ")"),
        line = step$line
      )
    }
  )
  irs <- lapply(Filter(function(s) !isTRUE(s$failed), tables), tab_table_ir, decl = decl)
  found <- c(
    step$unsupported,
    Filter(Negate(is.null), step_found),
    tab_flatten(lapply(irs, tab_ir_unsupported))
  )
  if (length(found)) {
    tab_fail_all(found)
  }

  inp <- proc_input(step, meta, last)
  st <- inp$st
  missing_vars <- setdiff(c(decl$class, decl$vars), st$order)
  if (length(missing_vars)) {
    abort_unsupported(
      paste0(
        "a CLASS or VAR variable that is not in the input data set (",
        toupper(missing_vars[1]),
        "; the ERROR text is not implemented)"
      ),
      step$line
    )
  }
  unexact <- function(what) {
    abort_unsupported(paste0("the log of this PROC TABULATE step (", what, ")"), step$line)
  }

  # WARNINGs of the declarations
  conflict <- c(decl$class[decl$class %in% tab_keywords], decl$vars[decl$vars %in% tab_keywords])
  conflict_text <- c(decl$class_text, decl$var_text)[conflict]
  if (length(conflict) && !identical(unname(conflict_text), conflict)) {
    unexact("a keyword-named variable not written in lower case")
  }
  warn <- if (length(conflict)) {
    paste0("WARNING: The variable ", conflict, " conflicts with the keyword of the same name.")
  } else {
    character()
  }
  # WARNING of a CLASS variable declared again (the second declaration is ignored)
  dup_warn <- character()
  # (one per repeat, in the order of the repeats, after the keyword WARNINGs)
  if (length(decl$dup)) {
    if (decl$dup_same) {
      unexact("a variable repeated inside one CLASS statement")
    }
    v <- tolower(decl$dup)
    if (!identical(decl$dup, v) || !identical(unname(decl$class_text[unique(v)]), unique(v))) {
      unexact("a repeated CLASS variable not written in lower case")
    }
    if (any(v %in% conflict)) {
      unexact("a keyword-named CLASS variable declared again")
    }
    dup_warn <- paste0(
      "WARNING: Class variable ",
      v,
      " was defined in a previous statement, duplicate definition will be ignored."
    )
  }
  other_warn <- length(decl$dup) > 0L || any(vapply(irs, tab_crosses_self, logical(1)))

  # ERROR: a character analysis variable
  char_vars <- decl$vars[vapply(
    decl$vars,
    function(v) identical(st$info[[v]]$type, "char"),
    logical(1)
  )]
  # ERROR: a name that is neither a CLASS / VAR variable nor a keyword (the first one)
  unknown <- NULL
  for (ir in irs) {
    for (d in ir$dims) {
      for (n in tab_nodes(d)) {
        if (identical(n$kind, "unknown")) {
          unknown <- n
          break
        }
      }
    }
    if (!is.null(unknown)) break
  }
  # ERRORs of the cells (family N): the first table that has one
  errs <- character()
  err_col_parts <- vector("list", length(irs))
  err_tables <- 0L
  for (i_ir in seq_along(irs)) {
    ir <- irs[[i_ir]]
    if (!is.null(unknown)) {
      break
    }
    cells <- tab_cells(ir)
    e_ir <- character(length(cells))
    e_col <- integer(length(cells))
    n_e <- 0L
    for (cell in cells) {
      v <- tab_cell_violations(cell$elems)
      if (!length(v)) {
        next
      }
      if (length(v) > 1L) {
        unexact("a table cell with more than one kind of violation")
      }
      path <- tab_nesting_path(cell$elems, decl)
      if (is.null(path)) {
        unexact("the nesting path of a table cell in an ERROR")
      }
      n_e <- n_e + 1L
      e_ir[n_e] <- paste0(
        "ERROR: ",
        tab_violation_text[[v]],
        " in the following nesting : ",
        path,
        "."
      )
      e_col[n_e] <- cell$col
    }
    e_ir <- e_ir[seq_len(n_e)]
    err_col_parts[[i_ir]] <- e_col[seq_len(n_e)]
    if (length(e_ir)) {
      err_tables <- err_tables + 1L
      if (err_tables == 1L) {
        errs <- e_ir
        err_line <- ir$line
      }
    }
  }

  err_cols <- c(integer(), unlist(err_col_parts))
  n_kinds <- (length(char_vars) > 0L) + !is.null(unknown) + (length(errs) > 0L)
  if (n_kinds > 1L) {
    unexact("ERRORs of more than one kind")
  }
  if (length(char_vars)) {
    if (length(warn) || other_warn) {
      unexact("an ERROR after a WARNING")
    }
    v <- char_vars[1]
    if (!identical(decl$var_text[[v]], v)) {
      unexact("a variable not written in lower case")
    }
    tab_abort_error(
      paste0("ERROR: Variable ", v, " in list does not match type prescribed for this list."),
      character(),
      decl$var_line,
      at_end = FALSE
    )
  }
  if (!is.null(unknown)) {
    if (length(warn) || other_warn) {
      unexact("an ERROR after a WARNING")
    }
    if (!identical(unknown$text, unknown$name)) {
      unexact("a name not written in lower case")
    }
    tab_abort_error(
      paste0("ERROR: The type of name (", unknown$name, ") is unknown."),
      character(),
      unknown$line
    )
  }
  if (length(errs)) {
    if (other_warn) {
      unexact("an ERROR after a WARNING of a CLASS declaration or a self-crossing")
    }
    if (err_tables > 1L) {
      unexact("ERRORs in more than one TABLE statement")
    }
    if (length(errs) > 1L && length(unique(err_cols)) > 1L) {
      unexact("ERRORs in more than one column of a table")
    }
    ls <- rt_linesize()
    if (any(nchar(c(warn, errs)) > ls)) {
      unexact("an ERROR or WARNING longer than the line size")
    }
    tab_abort_error(errs, warn, err_line)
  }
  # WARNING of a class variable crossed with itself (one per TABLE statement)
  self_warn <- vapply(
    Filter(tab_crosses_self, irs),
    function(ir) {
      paste0(
        "WARNING: A class variable is crossed with itself in the table statement at line ",
        ir$line,
        ".  This may cause unpredictable results."
      )
    },
    ""
  )
  if (length(warn) && length(self_warn)) {
    unexact("a keyword WARNING and a self-crossing WARNING in one step")
  }
  if (length(dup_warn) && length(self_warn)) {
    unexact("a repeated CLASS WARNING and a self-crossing WARNING in one step")
  }
  if (any(nchar(c(warn, dup_warn, self_warn)) > rt_linesize())) {
    unexact("a WARNING longer than the line size")
  }
  spec <- tab_spec(step, decl, irs, inp)
  reads <- list()
  if (!is.null(step$options$classdata)) {
    cstep <- step
    cstep$options$data <- step$options$classdata
    cstep$stmts <- list()
    reads$classdata <- proc_input(cstep, meta, NULL)
  }
  list(spec = spec, inp = inp, reads = reads, warnings = c(warn, dup_warn, self_warn))
}

# The procedure form (spec 12) ------------------------------------------------

# The options of the PROC TABULATE statement (proc_option_types, proc_form.R):
# the formal arguments of sas_tabulate_options().  FORMAT= is a format, given
# as its text.
proc_option_types$tabulate <- c(
  missing = "flag",
  exclusive = "flag",
  order = "string",
  format = "format"
)

#' Options of the PROC TABULATE statement
#'
#' Builds the `options` argument of [sas_proc_tabulate()]: one argument per
#' option of the PROC TABULATE statement that sasonr implements, with the
#' default of the statement. An option that is not an argument here is not
#' implemented. A plain list (`options = list(order = "freq")`) is accepted
#' too and checked by the same rules. The data set options DATA=, CLASSDATA=
#' and OUT= are arguments of the procedure (`data`, `classdata`, `out`), not
#' options. The FORMAT= option and the FORMAT statement do not clash: the
#' option is `options = sas_tabulate_options(format = "8.2")`, the statement
#' the `format` argument of the procedure (`format = c(x = "5.1")`).
#'
#' @param missing Missing values of the CLASS variables are levels.
#' @param exclusive With `classdata`: only the levels of the CLASSDATA= data
#'   set.
#' @param order The order of the class levels: `"internal"` (the default),
#'   `"formatted"`, `"freq"` or `"data"` (`"unformatted"` is `"internal"`).
#' @param format The format of the table cells, as its text (`"8.2"`,
#'   `"comma10.1"`).
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_tabulate_options(order = "freq", format = "8.1")
#' trial <- data.frame(arm = c("A", "B", "A"), age = c(34, 52, 41))
#' trial |>
#'   sas_proc_tabulate(
#'     options = sas_tabulate_options(format = "6.1"),
#'     class = arm,
#'     var = age,
#'     table = sas_tabulate_table("arm all, age*mean")
#'   )
#' @export
sas_tabulate_options <- function(missing = FALSE, exclusive = FALSE, order = NULL, format = NULL) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("tabulate", mget(nms, envir = environment()))
}

#' PROC TABULATE
#'
#' The procedure form of PROC TABULATE: one step on a data frame, without a
#' session. The result is a value (a `sasonr_proc_result`) that holds the
#' tables (one ODS table per page of each TABLE statement, one set per BY
#' group), the OUT= and ODS OUTPUT data sets, the listing and the messages of
#' the step; nothing is printed until the result is printed.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' `data` names a data set of the session (`data = "trial"`, or with data set
#' options `data = sas_dataset("trial", where = sas_expr("age > 30"))`),
#' `classdata` names a data set of the session too, and the step writes the
#' log, the listing and the output data sets of the session. Inside
#' `sas_proc_step()` the call is not run as written: the step gives it the
#' data sets of the session and the settings of the session.
#'
#' The options of the PROC statement are one argument, `options`
#' ([sas_tabulate_options()] or a plain list); `data`, `classdata` and `out`
#' are arguments of their own. Each statement is an argument named after it,
#' in the order of the step (a statement given twice is two arguments): CLASS
#' and VAR as variable names (`class = c(arm, sex)`, `var = age`) or the
#' statement's text (`class = "arm / order=freq"`), `table` built by
#' [sas_tabulate_table()] (`table = sas_tabulate_table("sex all, arm*n")`),
#' KEYLABEL as its text (`keylabel = "all = 'Total'"`), `by` as variable
#' names, `where` built by [sas_expr()], FORMAT and LABEL as named vectors
#' (`format = c(age = "5.1")`, `label = c(age = "Age (y)")`). A value held in
#' a variable is injected with `!!`.
#'
#' The variables of the data frames take their label, format, informat and
#' length from the column attributes, as for [sas_proc_means()].
#'
#' @param data A data frame (the input data set).
#' @param ... The statements, as arguments named after them.
#' @param classdata A data frame (the CLASSDATA= data set: the levels of the
#'   CLASS variable), or `NULL`.
#' @param out The name of the OUT= data set (a string), or `NULL`.
#' @param options The options of the PROC statement:
#'   [sas_tabulate_options()], or a list of them.
#' @param .settings The settings the procedure reads (LINESIZE, the user
#'   formats, the TITLE lines that head the listing, the ODS OUTPUT
#'   requests, ...): [sas_settings()].
#' @return A `sasonr_proc_result`, with the parts and the printing of the
#'   result of [sas_proc_means()]: `as_tibble()` and `tidy()` give the Table
#'   table as its ODS OUTPUT data set (the same data set as OUT=),
#'   `res@ods` the ODS OUTPUT data sets, `res@out` the OUT= data set,
#'   [sas_ods_listing()] the listing and [sas_log()] the messages; `res$call` the
#'   call. With BY groups the data set is not available.
#' @examples
#' trial <- data.frame(
#'   arm = c("A", "A", "A", "B", "B", "B"),
#'   sex = c("F", "M", "F", "M", "F", "M"),
#'   age = c(34, 41, 29, 52, 47, 38)
#' )
#' res <- trial |>
#'   sas_proc_tabulate(
#'     class = c(arm, sex),
#'     var = age,
#'     table = sas_tabulate_table("sex all, arm*age*(n mean)")
#'   )
#' res
#' # the cells as an OUT= data set
#' res <- trial |> sas_proc_tabulate(class = arm, table = sas_tabulate_table("arm, n"), out = "counts")
#' res@out$counts
#' @export
sas_proc_tabulate <- function(
  data,
  ...,
  classdata = NULL,
  out = NULL,
  options = NULL,
  .settings = sas_settings()
) {
  proc_form_call(
    "tabulate",
    list(data = data, classdata = classdata, out = out),
    list(data = substitute(data), classdata = substitute(classdata)),
    rlang::enexprs(...),
    options,
    NULL,
    .settings,
    match.call()
  )
}
