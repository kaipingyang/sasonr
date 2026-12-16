# The DATA step in its declared-input form, as the translator writes it (spec
# 12 section 9.1, section 13 step 6).
#
# A vectorised step (L1/L2) that reads one data set with SET, or several with
# MERGE and BY, in one unconditional statement at its top (or in a DOW loop,
# `dow = TRUE`) is written as
#
#   s |> sas_data_step(
#     data = "b", set = "a", by = id,
#     \(df) df |> dplyr::mutate(...) |> sas_data_output("b", keep = ...) |> sas_step(),
#     .sas_src = sas_src(...)
#   )
#
# The arguments declare what the step reads; the shell (ds_form_exec(),
# data_step_form.R) reads it (the read NOTEs, the sort check, FIRST./LAST.,
# IN=, END=) and the function is the code of the step after the reading.
# sas_run() runs the same function through the same shell, so a script and
# its run take one code path. Other steps keep the function of `work`; the
# script says why in a comment above the call (ds_form_translate()'s `why`).
#
# The reading checks of the shell (ds_form_check_step() and the helpers after
# it) work on the parsed step, so they live here, below the engine.

ds_form_fail <- function(...) {
  rlang::abort(paste0(...), class = c("sasonr_form_mismatch", "sasonr_error"))
}

# The declared-input form of a vectorised step: list(form) or list(why), why
# the step keeps the function of `work`.  `an`: its analysis; `step`: the
# parsed step; `cx`: the context of gen_vec_step() (its stages); `header`:
# the comment lines of the translation.
ds_form_translate <- function(an, step, cx, header) {
  no <- function(why) list(why = why)
  if (!is.null(an$file)) {
    return(no("the step writes a file (FILE, PUT)"))
  }
  if (isTRUE(an$output_pattern$snap)) {
    return(no("OUTPUT statements write rows where they stand"))
  }
  if (stmt_any(an$stmts, function(x) identical(x$stmt, "stop"))) {
    return(no("a STOP statement ends the step"))
  }
  if (length(cx$puts) || isTRUE(cx$put_at)) {
    return(no("PUT statements write to the log"))
  }
  if (length(an$hlookups)) {
    return(no("a hash object look-up"))
  }
  if (length(an$hash_outputs)) {
    return(no("a hash object writes a data set"))
  }
  outs <- an$dsir$slots$outputs
  if (length(outs) > 1L) {
    return(no("several output data sets"))
  }
  if (length(an$readers) != 1L) {
    return(no(
      if (length(an$readers)) "several reading statements" else "no SET or MERGE statement"
    ))
  }
  rd <- an$readers[[1]]
  if (!rd$stmt %in% c("set", "merge")) {
    return(no(paste0("reading with ", toupper(rd$stmt))))
  }
  kind <- rd$stmt
  # the data sets: names in WORK, IN= the only data set option
  inputs <- list()
  for (d in rd$datasets) {
    name <- sub("^work[.]", "", tolower(d$name))
    if (grepl(".", name, fixed = TRUE)) {
      return(no("a data set of another library"))
    }
    other <- setdiff(names(d$options), "in_var")
    if (length(other)) {
      return(no(paste0("data set options (", toupper(sub("_var$", "", other[1])), "=)")))
    }
    inputs <- c(
      inputs,
      list(list(name = name, in_var = tolower(d$options$in_var %||% NA_character_)))
    )
  }
  if (kind == "set" && length(inputs) != 1L) {
    return(no("SET with several data sets"))
  }
  if (kind == "set" && !is.na(inputs[[1]]$in_var)) {
    return(no("IN= on SET"))
  }
  if (length(an$dsir$slots$where$effective)) {
    return(no("a WHERE statement"))
  }
  by <- tolower(rd$by_spec$vars %||% character())
  if (any(rd$by_spec$descending %||% FALSE)) {
    return(no("BY DESCENDING"))
  }
  if (kind == "merge" && !length(by)) {
    return(no("MERGE without BY"))
  }
  end <- if (!is.null(rd$end)) tolower(rd$end)
  if (!is.null(end) && kind != "set") {
    return(no("END= on MERGE"))
  }
  # the reading as the program path's code does it: the data sets as stored
  src_lang <- cgi_run(source_item(an))
  reads <- lapply(inputs, function(i) {
    rlang::call2("sas_rt_ds", quote(work), i$name)
  })
  first <- list()
  if (kind == "set") {
    if (!identical(src_lang, reads[[1]])) {
      fix <- ds_form_length_fix(src_lang, reads[[1]])
      if (is.null(fix) || any(names(fix) %in% by)) {
        return(no("a variable is read with another length than stored"))
      }
      first <- list(list(kind = "mutate", code = fix))
    }
  } else {
    want <- rlang::call2(
      "sas_rt_merge_input",
      rlang::call2("list", !!!reads),
      by = cg_val(by),
      descending = cg_val(rep(FALSE, length(by))),
      in_vars = cg_val(vapply(inputs, `[[`, "", "in_var"))
    )
    if (!identical(src_lang, want)) {
      return(no("a variable is read with another length than stored"))
    }
  }
  data <- if (length(outs)) sub("^work[.]", "", tolower(outs[[1]]$name)) else "_null_"
  if (grepl(".", data, fixed = TRUE)) {
    return(no("an output data set of another library"))
  }
  dow <- FALSE
  for (s in step$stmts) {
    if (identical(s$stmt, "do") && ds_form_is_dow(s)) {
      dow <- TRUE
    }
  }
  # the reading statement in the place the shell takes it
  chk <- tryCatch(
    {
      ds_form_check_step(step, data, kind, inputs, by, end, dow)
      NULL
    },
    sasonr_error = function(e) sub("^(Unsupported|The arguments [^:]*): ", "", conditionMessage(e))
  )
  if (!is.null(chk)) {
    chk <- sub(" [(][[:upper:]]+ line [0-9]+[)]", "", strsplit(chk, "\n")[[1]][1])
    return(no(sub("[.]$", "", sub(" in the procedure form", "", chk))))
  }
  # the code after the reading: the stages of the reading go (the shell does
  # them), the rest stays as the program path runs it
  stages <- c(first, ds_form_body_stages(cx$stages, by, end))
  o <- if (length(outs)) outs[[1]]
  if (!is.null(o) && !identical(o$vars, o$out_names)) {
    return(no("RENAME (statement or data set option)"))
  }
  cond <- an$output_pattern$cond
  if (dow) {
    if (!identical(cond, paste0("last.", by[length(by)]))) {
      return(no("a DOW loop that does not write one row per BY group"))
    }
    # the shell takes one row per BY group from the function: no stage may
    # remove rows before the last row of each group is taken
    keeps_rows <- vapply(
      stages,
      function(s) {
        s$kind == "mutate" ||
          (s$kind == "raw" &&
            is.call(s$code) &&
            (identical(s$code[[1]], quote(dplyr::group_by)) ||
              identical(s$code[[1]], quote(dplyr::ungroup))))
      },
      NA
    )
    if (!all(keeps_rows)) {
      return(no("a DOW loop with a subsetting IF or DELETE"))
    }
    stages <- c(
      stages,
      list(list(kind = "filter", code = rlang::call2("sas_true", rlang::sym(cond))))
    )
    cond <- NULL
  }
  out_stage <- NULL
  if (!is.null(o)) {
    attrs <- ds_form_attrs_lang(an, step, inputs, o)
    if (is.character(attrs)) {
      return(no(attrs))
    }
    args <- list(
      data,
      keep = cg_val(o$vars),
      attrs = attrs,
      .when = if (!is.null(cond)) rlang::call2("sas_true", rlang::sym(cond))
    )
    out_stage <- rlang::call2("sas_data_output", !!!Filter(Negate(is.null), args))
  }
  x <- cgi(quote(df))
  for (s in ds_form_merge_mutates(stages)) {
    x <- cgi_pipe(
      x,
      switch(
        s$kind,
        mutate = rlang::call2(quote(dplyr::mutate), !!!s$code),
        filter = rlang::call2(quote(dplyr::filter), s$code),
        raw = s$code
      )
    )
  }
  if (!is.null(out_stage)) {
    x <- cgi_pipe(x, out_stage)
  }
  x <- cgi_pipe(x, rlang::call2("sas_step"))
  disp <- cgi_disp(x)
  fn <- cg_fn(alist(df = ), rlang::call2("{", cg_lang(disp)))
  used <- all.names(fn)
  if (any(c("work", ".log", ".lst", ".meta", ".symtab", ".titles", ".settings", ".df") %in% used)) {
    return(no("the step uses the session (macro variables, titles or attributes at run time)"))
  }
  list(
    # `items` is added by step_lay_out() when the step leaves the engine
    form = list(
      data = data,
      kind = kind,
      inputs = inputs,
      by = by,
      end = end,
      dow = dow,
      fn = fn,
      header = header,
      disp = list(disp)
    )
  )
}

# The mutate() of a LENGTH statement before SET that the program path's code
# applies to the data set it reads (`src` = `read |> dplyr::mutate(...)`), as
# a named list of column values; NULL for any other difference.
ds_form_length_fix <- function(src, read) {
  if (
    !is.call(src) ||
      !identical(src[[1]], quote(dplyr::mutate)) ||
      length(src) < 3L ||
      !identical(src[[2]], read)
  ) {
    return(NULL)
  }
  fix <- as.list(src)[-c(1L, 2L)]
  ok <- vapply(
    seq_along(fix),
    function(j) {
      e <- fix[[j]]
      is.call(e) &&
        identical(e[[1]], quote(sas_as_char)) &&
        identical(e[[2]], rlang::sym(names(fix)[j]))
    },
    NA
  )
  if (!all(ok)) {
    return(NULL)
  }
  fix
}

# The stages of a vectorised step after its reading: the sort check and the
# FIRST./LAST. and END= columns of the input stages go, the shell makes them.
ds_form_body_stages <- function(stages, by, end) {
  auto <- list()
  for (k in seq_along(by)) {
    keys <- rlang::syms(by[seq_len(k)])
    auto[[paste0("first.", by[k])]] <- rlang::call2("sas_by_first", !!!keys)
    auto[[paste0("last.", by[k])]] <- rlang::call2("sas_by_last", !!!keys)
  }
  if (!is.null(end)) {
    auto[[end]] <- quote(as.numeric(dplyr::row_number() == dplyr::n()))
  }
  out <- list()
  for (st in stages) {
    if (isTRUE(st$input)) {
      if (
        st$kind == "raw" &&
          is.call(st$code) &&
          identical(st$code[[1]], quote(sas_rt_check_sorted))
      ) {
        next
      }
      if (st$kind == "mutate") {
        nm <- names(st$code)
        drop <- vapply(
          seq_along(nm),
          function(j) nm[j] %in% names(auto) && identical(st$code[[j]], auto[[nm[j]]]),
          NA
        )
        st$code <- st$code[!drop]
        if (!length(st$code)) {
          next
        }
      }
    }
    st$input <- NULL
    out <- c(out, list(st))
  }
  out
}

# Adjacent mutate stages as one (render_pipeline()).
ds_form_merge_mutates <- function(stages) {
  merged <- list()
  for (s in stages) {
    k <- length(merged)
    if (s$kind == "mutate" && k > 0 && merged[[k]]$kind == "mutate") {
      merged[[k]]$code <- c(merged[[k]]$code, s$code)
    } else {
      merged <- c(merged, list(s))
    }
  }
  merged
}

# `sas_attrs()` of output `o`: the attributes that the step's statements give
# (LENGTH, FORMAT, INFORMAT, LABEL, ATTRIB), with the values of the analysis;
# NULL when there are none; a string (why the form does not fit) when the
# attributes the shell derives for the other variables (from the input data
# sets, or the first assignment) are not those of the analysis.
ds_form_attrs_lang <- function(an, step, inputs, o) {
  m <- out_meta(an)[[o$name]]
  given <- ds_form_stmt_attrs(step$stmts)
  in_meta <- lapply(inputs, function(i) an$meta[[i$name]])
  vars <- o$vars
  # the values of each variable looked up once for all variables (hashed
  # matches, not a scan of each list per variable)
  pick <- function(lst) list_lookup(lst, vars)
  pick_text <- function(lst) lapply(pick(lst), function(x) x$text)
  m_len <- pick(m$len)
  m_type <- pick(m$type)
  m_label <- pick(m$labels)
  m_format <- pick_text(m$formats)
  m_informat <- pick_text(m$informats)
  g_all <- pick(given)
  # the first input data set that has the variable
  src <- rep(NA_integer_, length(vars))
  for (k in seq_along(in_meta)) {
    im <- in_meta[[k]]
    if (!is.null(im)) {
      src[is.na(src) & vars %in% im$vars] <- k
    }
  }
  in_vals <- lapply(seq_along(in_meta), function(k) {
    im <- in_meta[[k]]
    if (is.null(im) || !any(src == k, na.rm = TRUE)) {
      return(NULL)
    }
    list(
      len = pick(im$len),
      label = pick(im$labels),
      format = pick_text(im$formats),
      informat = pick_text(im$informats)
    )
  })
  out <- vector("list", length(vars))
  for (j in seq_along(vars)) {
    want <- list(
      len = m_len[[j]] %||% 8L,
      label = m_label[[j]],
      format = m_format[[j]],
      informat = m_informat[[j]]
    )
    base <- if (!is.na(src[j])) {
      iv <- in_vals[[src[j]]]
      list(
        len = iv$len[[j]] %||% 8L,
        label = iv$label[[j]],
        format = iv$format[[j]],
        informat = iv$informat[[j]]
      )
    } else {
      list(
        len = if (identical(m_type[[j]], "char")) want$len else 8L,
        label = NULL,
        format = NULL,
        informat = NULL
      )
    }
    g <- g_all[[j]] %||% character()
    args <- list()
    for (f in names(want)) {
      if (f %in% g) {
        if (is.null(want[[f]])) {
          return("a statement that removes an attribute")
        }
        args[[if (f == "len") "length" else f]] <- want[[f]]
      } else {
        same <- if (f %in% c("format", "informat")) {
          identical(toupper(base[[f]] %||% ""), toupper(want[[f]] %||% ""))
        } else {
          identical(base[[f]], want[[f]])
        }
        if (!same) {
          return("attributes that a variable list or the input data sets give")
        }
      }
    }
    if (length(args)) {
      if (!is.null(args$length)) {
        args$length <- as.integer(args$length)
      }
      out[[j]] <- rlang::call2(
        if (identical(m_type[[j]], "char")) "sas_char" else "sas_num",
        !!!args
      )
    }
  }
  keep <- !vapply(out, is.null, NA)
  if (!any(keep)) {
    return(NULL)
  }
  out <- out[keep]
  nm <- vars[keep]
  if (anyDuplicated(nm)) {
    # as assignments by name: the place of the first, the value of the last
    u <- nm[!duplicated(nm)]
    out <- rev(out)[match(u, rev(nm))]
    nm <- u
  }
  names(out) <- nm
  rlang::call2("sas_attrs", !!!out)
}

# The values of the declared inputs as sas_data_step() takes them: `set`, a
# name; `merge`, the names with IN= as data set texts.
ds_form_decl <- function(form) {
  txt <- vapply(
    form$inputs,
    function(i) if (is.na(i$in_var)) i$name else paste0(i$name, "(in=", i$in_var, ")"),
    ""
  )
  if (form$kind == "set") list(set = txt, merge = NULL) else list(set = NULL, merge = txt)
}

# The arguments of the call in a script: data, set or merge (sas_dataset()
# for an IN= variable), by, end, dow.
ds_form_decl_args <- function(form) {
  ds <- lapply(form$inputs, function(i) {
    if (is.na(i$in_var)) {
      i$name
    } else {
      rlang::call2("sas_dataset", i$name, in_var = rlang::sym(i$in_var))
    }
  })
  inputs <- if (length(ds) == 1L) {
    ds[[1]]
  } else if (all(vapply(ds, is.character, NA))) {
    cg_val(unlist(ds))
  } else {
    rlang::call2("list", !!!ds)
  }
  by <- if (length(form$by) == 1L) {
    rlang::sym(form$by)
  } else if (length(form$by)) {
    rlang::call2("c", !!!rlang::syms(form$by))
  }
  args <- list(data = form$data)
  args[[form$kind]] <- inputs
  args$by <- by
  args$end <- form$end
  if (form$dow) {
    args$dow <- TRUE
  }
  args
}

# The function of a script step is the translation of its SAS text
# (`places = FALSE`: but for its NOTE places, `.at`, which a script without
# the log leaves out; cg_strip_at(), codegen_lang.R).
ds_form_same_fn <- function(fn, lang, places = TRUE) {
  a <- rlang::zap_srcref(body(fn))
  b <- rlang::zap_srcref(lang[[3]])
  if (!places) {
    a <- cg_strip_at(a)
    b <- cg_strip_at(b)
  }
  # the language objects themselves: every constant to its last bit
  # (a function literal of the step written with the braces air gives it is
  # the same function)
  identical(cg_unbrace_fn(a), cg_unbrace_fn(b))
}

# A script function that reads macro variables known only when it runs
# (sas_symget_num(), script_rt_probe.R) and the translation `lang` of its SAS
# text as resolved now: the same code once the reads are their values, c() of
# constants one vector on both sides and the NOTE places (`.at`) left out.
# The places of the text after a value on its line follow the value's
# length, so the translation (values and places of this run) is the code
# that runs (run.R).
ds_form_same_fn_values <- function(fn, lang) {
  a <- rlang::zap_srcref(body(fn))
  if (!any(c("sas_symget_num", "sas_symget") %in% all.names(a))) {
    return(FALSE)
  }
  identical(
    cg_unbrace_fn(rt_values_fold(a, TRUE)),
    cg_unbrace_fn(rt_values_fold(rlang::zap_srcref(lang[[3]]), FALSE))
  )
}

# `e` with each sas_symget_num() and sas_symget() call its value and each
# paste0() of strings one string (`read`), each c() of numeric constants one
# numeric vector and no `.at` argument.
rt_values_fold <- function(e, read) {
  if (!is.call(e)) {
    return(e)
  }
  head <- e[[1]]
  if (
    read && (identical(head, as.name("sas_symget_num")) || identical(head, as.name("sas_symget")))
  ) {
    return(eval(e, asNamespace("sasonr")))
  }
  nm <- names(e)
  if (!is.null(nm) && any(nm == ".at")) {
    e <- e[nm != ".at"]
  }
  for (i in seq_along(e)) {
    if (identical(e[[i]], quote(expr = )) || is.null(e[[i]])) {
      next
    }
    e[[i]] <- rt_values_fold(e[[i]], read)
  }
  if (read && identical(head, as.name("paste0")) && length(e) > 1L) {
    args <- as.list(e)[-1L]
    if (is.null(names(args)) && all(vapply(args, rlang::is_string, NA))) {
      return(paste0(unlist(args), collapse = ""))
    }
  }
  if (identical(head, as.name("c")) && length(e) > 1L) {
    args <- as.list(e)[-1L]
    if (
      is.null(names(args)) &&
        all(vapply(args, function(x) is.double(x) && is.null(attributes(x)), NA))
    ) {
      return(unlist(args))
    }
  }
  e
}

# The same check on a parsed DATA step.
ds_form_check_step <- function(step, data, kind, inputs, by, end, dow) {
  fail <- function(what) {
    ds_form_fail("The arguments of `sas_data_step()` do not match `.sas_src`: ", what, ".")
  }
  outs <- if (isTRUE(step$null)) {
    character()
  } else {
    sub("^work[.]", "", tolower(vapply(step$outputs, `[[`, "", "name")))
  }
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

ds_form_block_keys <- c("body", "then", "else", "stmts", "whens", "otherwise")

# Call `f` on every statement of a statement list, nested ones too.
ds_form_walk <- function(stmts, f) {
  for (s in stmts) {
    if (!is.list(s)) {
      next
    }
    if (!is.null(s$stmt)) {
      f(s)
    }
    # (only the block fields the statement has, in this order)
    for (k in ds_form_block_keys[ds_form_block_keys %in% names(s)]) {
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
  # fields by variable in a hashed environment (a named list grown by name is
  # copied per variable), returned as a list in the order first named
  store <- new.env(parent = emptyenv())
  keys <- list()
  add <- function(items, fields) {
    for (it in items) {
      vs <- switch(
        it$kind %||% "",
        name = tolower(it$name),
        range = tolower(expand_numbered_range(it$from, it$to)),
        character()
      )
      for (v in vs) {
        cur <- store[[v]]
        if (is.null(cur)) {
          keys[[length(keys) + 1L]] <<- v
        }
        store[[v]] <- union(cur, fields)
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
  keys <- unique(as.character(unlist(keys)))
  if (!length(keys)) {
    return(list())
  }
  out <- mget(keys, envir = store, inherits = FALSE)
  out[!vapply(out, is.null, NA)]
}
