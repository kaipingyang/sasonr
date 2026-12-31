# The DATA step in its declared-input form, as the translator writes it (spec
# 12 section 9.1, section 13 step 6).
#
# A vectorised step (L1/L2) that reads one data set with SET, or several with
# MERGE and BY, in one unconditional statement at its top (or in a DOW loop,
# `dow = TRUE`) is written as
#
#   s |> sas_data_step(
#     data = "b", set = "a", by = id,
#     \(df) df |> dplyr::mutate(...) |> sas_data_output("b", keep = ...),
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

# where_code_text() parsed back and compared by the NOTE text: a text that
# changes the expression falls back to the step of WORK instead of reaching
# sas_expr().
where_code_checked <- function(e) {
  fail <- function() {
    rlang::abort(
      "a WHERE expression that cannot be written back",
      class = c("sasonr_where_code", "sasonr_unsupported", "sasonr_error")
    )
  }
  code <- tryCatch(where_code_text(e), sasonr_error = function(err) NULL)
  if (is.null(code)) {
    fail()
  }
  back <- tryCatch(sas_parse_expr(code, where = TRUE), sasonr_error = function(err) NULL)
  if (is.null(back)) {
    fail()
  }
  norm <- tryCatch(where_text(e), sasonr_error = function(err) NULL)
  back_norm <- tryCatch(where_text(back), sasonr_error = function(err) NULL)
  if (is.null(norm) || is.null(back_norm) || !identical(norm, back_norm)) {
    fail()
  }
  list(code = code, norm = norm)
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
  # the data sets: names in WORK or a library, with IN= and data set options
  for (d in rd$datasets) {
    other <- setdiff(
      names(d$options),
      c("in_var", "keep", "drop", "rename", "where", "firstobs", "obs")
    )
    if (length(other)) {
      return(no(paste0("data set options (", toupper(sub("_var$", "", other[1])), "=)")))
    }
  }
  inputs <- tryCatch(
    lapply(rd$datasets, ds_form_input_fields),
    sasonr_where_code = function(e) NULL
  )
  if (is.null(inputs)) {
    return(no("a WHERE expression that cannot be written back"))
  }
  stmt_where <- an$dsir$slots$where$effective
  if (!is.null(stmt_where)) {
    sw <- tryCatch(where_code_checked(stmt_where), sasonr_where_code = function(e) NULL)
    if (is.null(sw)) {
      return(no("a WHERE expression that cannot be written back"))
    }
    inputs <- lapply(inputs, function(i) {
      if (is.null(i$where)) {
        i$where <- sw$code
        i$where_norm <- sw$norm
      }
      i
    })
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
  old_reads <- cg_state$reads
  cg_state$reads <- NULL
  reads <- tryCatch(
    lapply(rd$datasets, function(d) {
      rec <- ds_opts_record(d)
      cgi_run(ds_opts_apply(rec, an, where = an$dsir$slots$where$effective, truncate = FALSE))
    }),
    finally = {
      cg_state$reads <- old_reads
    }
  )
  first <- list()
  if (kind == "set") {
    iv <- vapply(inputs, `[[`, "", "in_var")
    if (length(reads) == 1L && all(is.na(iv))) {
      if (!identical(src_lang, reads[[1]])) {
        fix <- ds_form_length_fix(src_lang, reads[[1]])
        if (is.null(fix) || any(names(fix) %in% by)) {
          return(no("a variable is read with another length than stored"))
        }
        first <- list(list(kind = "mutate", code = fix))
      }
    } else {
      want_args <- list(
        rlang::call2("list", !!!reads),
        in_vars = cg_val(iv)
      )
      if (length(by) && length(reads) > 1L) {
        want_args$by <- cg_val(by)
        want_args$descending <- cg_val(rep(FALSE, length(by)))
      }
      want <- rlang::call2("sas_rt_set_input", !!!want_args)
      if (!identical(src_lang, want)) {
        return(no("a variable is read with another length than stored"))
      }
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
  data <- if (length(outs)) {
    sub("^work[.]", "", tolower(vapply(outs, `[[`, "", "name")))
  } else {
    "_null_"
  }
  if (anyDuplicated(data)) {
    return(no("an output data set named twice"))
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
  # the description of each output data set (keep, rename, attrs), given in
  # the first sas_data_output() call that writes it
  # (the output metadata and the statements' attributes once for all
  # outputs: per output they made many output data sets quadratic)
  out_args <- list()
  metas <- out_meta(an)
  given <- ds_form_stmt_attrs(step$stmts)
  for (o in outs) {
    attrs <- ds_form_attrs_lang(an, inputs, o, metas[[o$name]], given)
    if (is.character(attrs)) {
      return(no(attrs))
    }
    ren <- o$vars != o$out_names
    out_args[[sub("^work[.]", "", tolower(o$name))]] <- list(
      keep = o$vars,
      rename = if (any(ren)) stats::setNames(o$vars[ren], o$out_names[ren]),
      attrs = attrs
    )
  }
  if (isTRUE(an$output_pattern$snap)) {
    # each OUTPUT statement where it stands
    stages <- ds_form_snap_stages(stages, data, out_args)
    if (is.character(stages)) {
      return(no(stages))
    }
  } else if (length(outs)) {
    stages <- c(
      stages,
      list(list(
        kind = "raw",
        code = ds_form_output_call(
          NULL,
          data,
          out_args,
          if (!is.null(cond)) rlang::call2("sas_true", rlang::sym(cond))
        )
      ))
    )
  }
  stages <- ds_form_masks(stages)
  x <- cgi(quote(df))
  for (s in ds_form_merge_mutates(stages)) {
    for (st in stage_calls(s)) {
      x <- cgi_pipe(x, st)
    }
  }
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
  auto <- by_flag_calls(by)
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

# A sas_data_output() call: the rows of `when` (NULL: all) to the data sets
# `to` (NULL: all of `data`), with the description (`out_args`: keep,
# rename, attrs per data set) of the data sets no earlier call named
# (`seen`, an environment whose `names` it updates).
ds_form_output_call <- function(to, data, out_args, when, seen = NULL) {
  targets <- to %||% data
  new <- if (is.null(seen)) targets else setdiff(targets, seen$names)
  if (!is.null(seen)) {
    seen$names <- union(seen$names, targets)
  }
  args <- list()
  if (!is.null(to) || length(data) == 1L) {
    args <- list(if (length(targets) == 1L) targets else cg_val(targets))
  }
  lang_of <- list(
    keep = function(v) cg_val(v),
    rename = function(v) rlang::call2("c", !!!as.list(v)),
    attrs = function(v) v
  )
  for (a in names(lang_of)) {
    vals <- lapply(out_args[new], `[[`, a)
    has <- !vapply(vals, is.null, NA)
    if (!any(has)) {
      next
    }
    same <- all(has) && all(vapply(vals[-1L], identical, NA, vals[[1L]]))
    args[[a]] <- if (same && identical(new, targets)) {
      lang_of[[a]](vals[[1L]])
    } else {
      rlang::call2("list", !!!lapply(vals[has], lang_of[[a]]))
    }
  }
  args$.when <- when
  rlang::call2("sas_data_output", !!!args)
}

# The stages of a step whose OUTPUT statements write where they stand: each a
# sas_data_output() call in its place, with the output data set descriptions
# (keep, rename, attrs) of the form.  A string when the form does not fit.
ds_form_snap_stages <- function(stages, data, out_args) {
  is_snap <- function(st) {
    st$kind == "raw" &&
      is.call(st$code) &&
      identical(st$code[[1]], as.name("sas_data_output"))
  }
  seen <- new.env(parent = emptyenv())
  seen$names <- character()
  out <- list()
  at <- integer()
  for (st in stages) {
    if (st$kind == "mutate" && ".r" %in% names(st$code)) {
      st$code <- st$code[names(st$code) != ".r"]
      if (!length(st$code)) {
        next
      }
    }
    if (is_snap(st)) {
      a <- as.list(st$code)[-1L]
      nms <- names(a) %||% rep("", length(a))
      pick <- which(nms == "")
      if (!length(pick)) {
        return("an OUTPUT statement without a target")
      }
      target <- a[[pick[1L]]]
      to_names <- if (is.character(target)) {
        tolower(sub("^work[.]", "", target))
      } else if (is.call(target) && identical(target[[1]], as.name("c"))) {
        vals <- as.list(target)[-1L]
        if (!all(vapply(vals, is.character, NA))) {
          return("an OUTPUT target that is not a data set name")
        }
        tolower(sub("^work[.]", "", unlist(vals, use.names = FALSE)))
      } else {
        return("an OUTPUT target that is not a data set name")
      }
      to <- match(to_names, data)
      if (anyNA(to)) {
        return("an OUTPUT target that is not a data set of the step")
      }
      when <- a$.when
      if (!is.null(when) && is.character(when) && length(when) == 1L) {
        when <- rlang::sym(when)
      }
      st <- list(
        kind = "raw",
        code = ds_form_output_call(
          data[to],
          data,
          out_args,
          when,
          seen
        ),
        output = TRUE
      )
      at <- c(at, length(out) + 1L)
    }
    out <- c(out, list(st))
  }
  if (!all(data %in% seen$names)) {
    return("an output data set that no OUTPUT statement writes")
  }
  # the shell orders the rows of the calls by their positions: no stage
  # between two calls may remove rows
  if (length(at) > 1L) {
    for (k in seq(at[1L] + 1L, at[length(at)] - 1L, length.out = max(0L, diff(range(at)) - 1L))) {
      st <- out[[k]]
      keeps <- st$kind == "mutate" ||
        isTRUE(st$output) ||
        (st$kind == "raw" &&
          is.call(st$code) &&
          (identical(st$code[[1]], quote(dplyr::group_by)) ||
            identical(st$code[[1]], quote(dplyr::ungroup))))
      if (!keeps) {
        return("a subsetting IF or DELETE between OUTPUT statements")
      }
    }
  }
  for (k in seq_along(out)) {
    out[[k]]$output <- NULL
  }
  out
}

# The guard columns of IF conditions (`.g<k>`, codegen_tidy.R) in the
# stages of the declared-input form: a guard used once, where its condition
# evaluates on every row as the mask did (`.when` of sas_data_output(), the
# condition of dplyr::if_else(), the first condition of sas_if_else()), and
# whose variables no stage assigns between the guard and that use, is
# written there; any other keeps its column, named after its condition
# (`.if_x_pos`), and is dropped at the end of the step (a name that starts
# with a dot never goes out).
ds_form_masks <- function(stages) {
  # (`.out`: the condition of an OUTPUT at the end of the step)
  is_guard <- function(nm) grepl("^[.](g[0-9]+|out)$", nm)
  defs <- list()
  for (i in seq_along(stages)) {
    st <- stages[[i]]
    if (st$kind == "mutate" && !is.null(names(st$code))) {
      for (j in which(is_guard(names(st$code)))) {
        defs[[names(st$code)[j]]] <- c(i, j)
      }
    }
  }
  if (!length(defs)) {
    return(stages)
  }
  # every item (a mutate value, or the code of another stage) has an id, the
  # names it mentions (all.names(), kept current), the guards among them
  # (`gn`) and, for each guard, the ids of the items that name it: the uses
  # of a guard are found without a scan of every item per guard (quadratic
  # in nested IF-THEN DO blocks and in OUTPUT statements to many data sets),
  # and the names of an item are updated, not taken again, when a guard is
  # written into it or renamed
  items_of <- function(st) if (st$kind == "mutate") st$code else list(st$code)
  n_items <- vapply(stages, function(st) length(items_of(st)), 1L)
  ids <- vector("list", length(stages))
  stage_of <- integer(sum(n_items))
  nms <- vector("list", sum(n_items))
  gn <- vector("list", sum(n_items))
  idx <- new.env(parent = emptyenv())
  note <- function(id) {
    for (h in unique(gn[[id]])) {
      idx[[h]] <- c(idx[[h]], id)
    }
  }
  n_id <- 0L
  for (i in seq_along(stages)) {
    items <- items_of(stages[[i]])
    ids[[i]] <- n_id + seq_len(n_items[[i]])
    for (j in seq_along(items)) {
      n_id <- n_id + 1L
      stage_of[[n_id]] <- i
      nms[n_id] <- list(all.names(items[[j]]))
      gn[n_id] <- list(nms[[n_id]][is_guard(nms[[n_id]])])
      note(n_id)
    }
  }
  def_ids <- vapply(defs, function(d) ids[[d[1L]]][[d[2L]]], 1L)
  taken <- character()
  for (g in names(defs)) {
    i <- defs[[g]][1L]
    did <- def_ids[[g]]
    j <- match(did, ids[[i]])
    expr <- stages[[i]]$code[[j]]
    uses <- ds_form_guard_uses(stages, g, i, j, ids, stage_of, gn, idx[[g]])
    inline <- length(uses) == 1L &&
      uses[[1]]$safe &&
      !ds_form_assigned_between(stages, nms[[did]], i, j, uses[[1]]$i, uses[[1]]$j)
    if (inline) {
      u <- uses[[1]]
      uid <- ids[[u$i]][[u$j]]
      if (stages[[u$i]]$kind == "mutate") {
        stages[[u$i]]$code[[u$j]] <- ds_form_subst(stages[[u$i]]$code[[u$j]], g, expr)
      } else {
        stages[[u$i]]$code <- ds_form_subst(stages[[u$i]]$code, g, expr)
      }
      # (the one mention of g replaced by the names of its condition)
      nms[uid] <- list(c(nms[[uid]][-match(g, nms[[uid]])], nms[[did]]))
      gn[uid] <- list(c(gn[[uid]][-match(g, gn[[uid]])], gn[[did]]))
      note(uid)
      # (the later items of this stage move up: positions follow the ids)
      stages[[i]]$code <- stages[[i]]$code[-j]
      ids[[i]] <- ids[[i]][-j]
      stage_of[[did]] <- NA_integer_
      next
    }
    nm <- ds_form_mask_name(expr, taken)
    taken <- c(taken, nm)
    names(stages[[i]]$code)[j] <- nm
    sym <- rlang::sym(nm)
    # (only the items of this stage and the later ones that name g change)
    cand <- unique(idx[[g]])
    cand <- cand[!is.na(stage_of[cand]) & stage_of[cand] >= i]
    for (id in cand) {
      k <- stage_of[[id]]
      if (stages[[k]]$kind == "mutate") {
        jj <- match(id, ids[[k]])
        stages[[k]]$code[[jj]] <- ds_form_subst(stages[[k]]$code[[jj]], g, sym)
      } else {
        stages[[k]]$code <- ds_form_subst(stages[[k]]$code, g, sym)
      }
      nms[[id]][nms[[id]] == g] <- nm
      gn[id] <- list(gn[[id]][gn[[id]] != g])
    }
  }
  stages <- Filter(function(st) st$kind != "mutate" || length(st$code) > 0L, stages)
  # the guards of nested IF statements written into each other: one flat
  # chain per nesting (ds_form_flat_and_then())
  for (k in seq_along(stages)) {
    if (stages[[k]]$kind == "mutate") {
      stages[[k]]$code <- lapply(stages[[k]]$code, ds_form_flat_and_then)
    } else {
      stages[[k]]$code <- ds_form_flat_and_then(stages[[k]]$code)
    }
  }
  stages
}

# `e` with each AND-THEN chain nested in its first condition (the guards of
# nested IF statements, `sas_if_else(sas_if_else(a ~ b, .else = FALSE) ~ c,
# .else = FALSE)`) written as one flat chain (ds_form_and_then_lang()):
# nested IF-THEN DO blocks give one call, not one call per level, and the
# text stays within the nesting R's parser reads.  A chain of two conditions
# keeps its form.  The nesting is followed with a loop (linear in its depth).
ds_form_flat_and_then <- function(e) {
  if (!is.call(e) || !("sas_if_else" %in% all.names(e))) {
    return(e)
  }
  walk <- function(x) {
    if (!is.call(x)) {
      return(x)
    }
    p <- ds_form_and_then(x)
    if (!is.null(p)) {
      tails <- list()
      repeat {
        q <- ds_form_and_then(p[[1L]])
        if (is.null(q)) {
          break
        }
        tails[[length(tails) + 1L]] <- p[-1L]
        p <- q
      }
      if (length(tails)) {
        parts <- c(p, unlist(rev(tails), recursive = FALSE))
        return(ds_form_and_then_lang(lapply(parts, walk)))
      }
    }
    parts <- as.list(x)
    sub <- which(vapply(parts, is.call, NA))
    sub <- sub[sub > 1L]
    if (!length(sub)) {
      return(x)
    }
    for (k in sub) {
      parts[[k]] <- walk(parts[[k]])
    }
    as.call(parts)
  }
  walk(e)
}

# The uses of guard `g` (defined by item `j0` of stage `i0`), in the order
# of the stages and items: list(i, j, safe), once per mention, `safe` when
# the use evaluates the guard's condition on every row.  `cand`: the ids of
# the items that have named `g` (ds_form_masks(); `ids` and `stage_of` as
# there, `nms` the guard names of each item, `gn` there).
ds_form_guard_uses <- function(stages, g, i0, j0, ids, stage_of, nms, cand) {
  cand <- unique(cand)
  cand <- cand[!is.na(stage_of[cand])]
  if (!length(cand)) {
    return(list())
  }
  sym <- as.name(g)
  si <- stage_of[cand]
  sj <- vapply(seq_along(cand), function(k) match(cand[[k]], ids[[si[[k]]]]), 1L)
  uses <- list()
  for (k in order(si, sj)) {
    i <- si[[k]]
    j <- sj[[k]]
    if (i < i0 || (i == i0 && j <= j0)) {
      next
    }
    n <- sum(nms[[cand[[k]]]] == g)
    if (!n) {
      next
    }
    st <- stages[[i]]
    e <- if (st$kind == "mutate") st$code[[j]] else st$code
    safe <- n == 1L && ds_form_guard_safe(e, sym)
    uses <- c(uses, rep(list(list(i = i, j = j, safe = safe)), n))
  }
  uses
}

ds_form_guard_safe <- function(e, sym) {
  if (!is.call(e)) {
    return(FALSE)
  }
  f <- e[[1]]
  if (identical(f, as.name("sas_data_output"))) {
    return(identical(e$.when, sym) || identical(e$.when, rlang::call2("sas_true", sym)))
  }
  if (identical(f, quote(dplyr::if_else))) {
    return(identical(e[[2]], sym))
  }
  if (identical(f, as.name("sas_if_else"))) {
    a <- e[[2]]
    unnamed <- is.null(names(e)) || !nzchar(names(e)[2])
    return(unnamed && is.call(a) && identical(a[[1]], as.name("~")) && identical(a[[2]], sym))
  }
  FALSE
}

# TRUE when a stage assigns one of `reads` after item `j0` of stage `i0` and
# before item `j1` of stage `i1` (an item without a name, or a stage that is
# not a mutate, a filter or an output, may assign anything).
ds_form_assigned_between <- function(stages, reads, i0, j0, i1, j1) {
  for (i in seq(i0, i1)) {
    st <- stages[[i]]
    if (st$kind == "mutate") {
      nms <- names(st$code) %||% rep("", length(st$code))
      lo <- if (i == i0) j0 + 1L else 1L
      hi <- if (i == i1) j1 - 1L else length(nms)
      if (lo <= hi) {
        nn <- nms[lo:hi]
        if (any(!nzchar(nn)) || any(nn %in% reads)) {
          return(TRUE)
        }
      }
    } else if (st$kind == "filter") {
      # the condition would see fewer rows (and write fewer NOTEs)
      return(TRUE)
    } else if (i != i1 && st$kind == "raw") {
      if (!(is.call(st$code) && identical(st$code[[1]], as.name("sas_data_output")))) {
        return(TRUE)
      }
    }
  }
  FALSE
}

# `e` with symbol `g` replaced by `by` (`sas_true(sas_true(c))` as
# `sas_true(c)`, `sas_true(g)` as `by` when `by` is a truth value
# (ds_form_is_truth()): the truth of a truth value is itself).
ds_form_subst <- function(e, g, by) {
  if (is.name(e)) {
    return(if (identical(e, as.name(g))) by else e)
  }
  if (!is.call(e)) {
    return(e)
  }
  if (identical(e, rlang::call2("sas_true", as.name(g))) && is.call(by) && ds_form_is_truth(by)) {
    return(by)
  }
  for (k in seq_along(e)) {
    if (!is.null(e[[k]]) && !identical(e[[k]], quote(expr = ))) {
      e[[k]] <- ds_form_subst(e[[k]], g, by)
    }
  }
  if (
    identical(e[[1]], as.name("sas_true")) &&
      length(e) == 2L &&
      is.call(e[[2]]) &&
      identical(e[[2]][[1]], as.name("sas_true"))
  ) {
    e <- e[[2]]
  }
  e
}

# The conditions of an AND-THEN chain (each evaluated only on the rows where
# the earlier ones hold, as nested IF statements evaluate them), or NULL:
# `sas_if_else(a ~ b, .else = FALSE)` gives a, b; the flat form
# `sas_if_else(!a ~ FALSE, !b ~ FALSE, .else = c)` gives a, b, c.
ds_form_and_then <- function(e) {
  if (!is.call(e) || !identical(e[[1]], as.name("sas_if_else")) || length(e) < 3L) {
    return(NULL)
  }
  nm <- names(e)
  k <- length(e)
  if (is.null(nm) || nm[k] != ".else" || any(nzchar(nm[2:(k - 1L)]))) {
    return(NULL)
  }
  arms <- as.list(e)[2:(k - 1L)]
  is_arm <- function(a) is.call(a) && length(a) == 3L && identical(a[[1]], as.name("~"))
  if (!all(vapply(arms, is_arm, NA))) {
    return(NULL)
  }
  if (length(arms) == 1L && identical(e[[k]], FALSE)) {
    return(list(arms[[1]][[2]], arms[[1]][[3]]))
  }
  neg <- vapply(
    arms,
    function(a) {
      l <- a[[2]]
      identical(a[[3]], FALSE) && is.call(l) && length(l) == 2L && identical(l[[1]], as.name("!"))
    },
    NA
  )
  if (!all(neg)) {
    return(NULL)
  }
  c(lapply(arms, function(a) a[[2]][[2]]), list(e[[k]]))
}

# The AND-THEN chain of the conditions `parts` as one call: each but the last
# negated, a row where it does not hold is FALSE, the last on the remaining
# rows: `sas_if_else(!a ~ FALSE, !b ~ FALSE, .else = c)`.  A condition that
# is not a truth value (logical without missing values) is negated through
# sas_true().
ds_form_and_then_lang <- function(parts) {
  m <- length(parts)
  arms <- lapply(parts[-m], function(p) {
    rlang::call2(
      "~",
      rlang::call2("!", if (ds_form_is_truth(p)) p else rlang::call2("sas_true", p)),
      FALSE
    )
  })
  rlang::call2("sas_if_else", !!!arms, .else = parts[[m]])
}

# TRUE when the generated condition `e` gives TRUE or FALSE on every row: a
# sas_true() call, a guard column (`.g1`, `.if_x_pos`), a negation, a
# conjunction or disjunction of such, an AND-THEN chain whose last condition
# is such.
ds_form_is_truth <- function(e) {
  if (is.name(e)) {
    return(grepl("^[.](g[0-9]+$|if($|_)|out$)", as.character(e)))
  }
  if (isTRUE(e) || isFALSE(e)) {
    return(TRUE)
  }
  if (!is.call(e) || !is.name(e[[1]])) {
    return(FALSE)
  }
  f <- as.character(e[[1]])
  if (f == "sas_true") {
    return(TRUE)
  }
  if (f == "!" && length(e) == 2L) {
    return(ds_form_is_truth(e[[2]]))
  }
  if (is_guard_compare(e)) {
    return(TRUE)
  }
  if (f %in% c("&", "|") && length(e) == 3L) {
    return(ds_form_is_truth(e[[2]]) && ds_form_is_truth(e[[3]]))
  }
  if (f == "(" && length(e) == 2L) {
    return(ds_form_is_truth(e[[2]]))
  }
  if (f == "sas_if_else") {
    p <- ds_form_and_then(e)
    return(!is.null(p) && ds_form_is_truth(p[[length(p)]]))
  }
  FALSE
}

# A readable column name for the mask of condition `e`: `.if_` and its
# words (`x > 0`: `.if_x_pos`, `sas_eq(sex, "F")`: `.if_sex_eq_f`), at most
# 30 characters, unique among `taken`.
ds_form_mask_name <- function(e, taken) {
  ops <- c(
    sas_gt = "gt",
    sas_lt = "lt",
    sas_ge = "ge",
    sas_le = "le",
    sas_eq = "eq",
    sas_ne = "ne",
    `>` = "gt",
    `<` = "lt",
    `>=` = "ge",
    `<=` = "le",
    `==` = "eq",
    `!=` = "ne"
  )
  num <- function(x) {
    t <- format(x, digits = 15)
    gsub("[^a-z0-9]", "", sub("^-", "m", gsub(".", "p", t, fixed = TRUE)))
  }
  words <- function(e) {
    if (is.name(e)) {
      return(gsub("[^a-z0-9]+", "_", sub("^[.](if|else)_", "", tolower(as.character(e)))))
    }
    if (is.numeric(e) && length(e) == 1L) {
      return(num(e))
    }
    if (is.character(e) && length(e) == 1L) {
      return(substr(gsub("[^a-z0-9]+", "", tolower(e)), 1L, 10L))
    }
    if (!is.call(e)) {
      return("")
    }
    f <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
    a <- as.list(e)[-1L]
    a <- a[is.null(names(a)) | !nzchar(names(a) %||% rep("", length(a)))]
    if (f %in% c("sas_true", "(") && length(a) == 1L) {
      return(words(a[[1]]))
    }
    # (a comparison of a guard, `!is.na(x) & x > c`: named as `x > c`)
    if (is_guard_compare(e)) {
      return(words(if (f == "&") a[[2]] else a[[1]]))
    }
    if (f == "!" && length(a) == 1L) {
      return(paste0("not_", words(a[[1]])))
    }
    if (f %in% c("&", "|", "&&", "||") && length(a) == 2L) {
      return(paste(
        words(a[[1]]),
        if (f %in% c("&", "&&")) "and" else "or",
        words(a[[2]]),
        sep = "_"
      ))
    }
    if (f %in% names(ops) && length(a) == 2L) {
      lhs <- words(a[[1]])
      rhs <- a[[2]]
      if (is.numeric(rhs) && length(rhs) == 1L && !is.na(rhs) && rhs == 0) {
        if (ops[[f]] == "gt") {
          return(paste0(lhs, "_pos"))
        }
        if (ops[[f]] == "lt") return(paste0(lhs, "_neg"))
      }
      return(paste(lhs, ops[[f]], words(rhs), sep = "_"))
    }
    f <- sub("^sas_(f|fn)_", "", sub("^sas_rt_", "", f))
    paste(c(gsub("[^a-z0-9]+", "", tolower(f)), vapply(a, words, "")), collapse = "_")
  }
  w <- gsub("_+", "_", gsub("^_|_$", "", words(e)))
  base <- paste0(".if", if (nzchar(w)) paste0("_", substr(w, 1L, 26L)))
  base <- sub("_$", "", base)
  nm <- base
  k <- 1L
  while (nm %in% taken) {
    k <- k + 1L
    nm <- paste0(base, "_", k)
  }
  nm
}

# `sas_attrs()` of output `o`: the attributes that the step's statements give
# (LENGTH, FORMAT, INFORMAT, LABEL, ATTRIB), with the values of the analysis;
# NULL when there are none; a string (why the form does not fit) when the
# attributes the shell derives for the other variables (from the input data
# sets, or the first assignment) are not those of the analysis.  `m`: the
# output's metadata (out_meta()); `given`: ds_form_stmt_attrs() of the step.
ds_form_attrs_lang <- function(an, inputs, o, m, given) {
  in_meta <- lapply(inputs, function(i) an$meta[[i$name]])
  vars <- o$vars
  # the values of each variable looked up once for all variables (hashed
  # matches, not a scan of each list per variable); the output's metadata by
  # the output names (RENAME), the rest by the names in the step
  pick <- function(lst, by = vars) list_lookup(lst, by)
  pick_text <- function(lst, by = vars) lapply(pick(lst, by), function(x) x$text)
  on <- o$out_names
  m_len <- descriptor_lookup(m, "lengths", on)
  m_type <- descriptor_lookup(m, "types", on)
  m_label <- descriptor_lookup(m, "labels", on)
  m_format <- lapply(descriptor_lookup(m, "formats", on), function(x) x$text)
  m_informat <- lapply(descriptor_lookup(m, "informats", on), function(x) x$text)
  g_all <- pick(given)
  # the first input data set that has the variable
  src <- rep(NA_integer_, length(vars))
  for (k in seq_along(in_meta)) {
    im <- in_meta[[k]]
    if (!is.null(im)) {
      src[is.na(src) & vars %in% im@names] <- k
    }
  }
  in_vals <- lapply(seq_along(in_meta), function(k) {
    im <- in_meta[[k]]
    if (is.null(im) || !any(src == k, na.rm = TRUE)) {
      return(NULL)
    }
    list(
      len = descriptor_lookup(im, "lengths", vars),
      label = descriptor_lookup(im, "labels", vars),
      format = lapply(descriptor_lookup(im, "formats", vars), function(x) x$text),
      informat = lapply(descriptor_lookup(im, "informats", vars), function(x) x$text)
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

# The input of a parsed SET/MERGE data set: its name, IN= and the data set
# options keep/drop/rename. `opts` keeps the parsed options for ds_in_plan().
ds_form_input_fields <- function(d) {
  o <- d$options
  bad <- setdiff(
    names(o),
    c("keep", "drop", "rename", "where", "firstobs", "obs", "in_var")
  )
  if (length(bad)) {
    abort_unsupported_construct(paste0(
      "the data set option ",
      toupper(sub("_var$", "", bad[1])),
      "= in the procedure form"
    ))
  }
  items <- function(x) {
    if (is.null(x)) {
      return(NULL)
    }
    v <- vapply(
      x,
      function(it) {
        nm <- if (identical(it$kind, "range")) {
          paste0(it$from, "-", it$to)
        } else {
          it$text %||% it$name
        }
        if (!is.character(nm) || length(nm) != 1L) {
          abort_unsupported_construct("a variable list in a data set option in the procedure form")
        }
        tolower(nm)
      },
      ""
    )
    sort(unique(v))
  }
  ren <- o$rename
  if (!is.null(ren)) {
    ren <- stats::setNames(tolower(unname(ren)), tolower(names(ren)))
    ren <- ren[order(names(ren))]
  }
  wh <- if (is.null(o$where)) NULL else where_code_checked(o$where)
  list(
    name = sub("^work[.]", "", tolower(d$name)),
    in_var = tolower(o$in_var %||% NA_character_),
    keep = items(o$keep),
    drop = items(o$drop),
    rename = ren,
    where = wh$code,
    where_norm = wh$norm,
    firstobs = o$firstobs,
    obs = o$obs,
    opts = o
  )
}

# The fields compared by ds_form_check_step(); the parsed option nodes carry
# source positions and are not part of the comparison.
ds_form_input_norm <- function(i) {
  i$opts <- NULL
  i$where <- NULL
  i
}

# The WHERE statement that applies (the last one, nested statements too).
ds_form_step_where <- function(step) {
  last <- NULL
  ds_form_walk(step$stmts, function(s) {
    if (identical(s$stmt, "where")) {
      last <<- s$cond
    }
  })
  if (is.null(last)) {
    return(NULL)
  }
  list(norm = where_text(last))
}

# The option text of a declared input (ds_form_decl()).
ds_form_input_opts <- function(i) {
  parts <- list(
    keep = if (!is.null(i$keep)) paste0("keep=", paste(i$keep, collapse = " ")),
    drop = if (!is.null(i$drop)) paste0("drop=", paste(i$drop, collapse = " ")),
    rename = if (!is.null(i$rename)) {
      paste0("rename=(", paste0(names(i$rename), "=", i$rename, collapse = " "), ")")
    },
    where = if (!is.null(i$where)) paste0("where=(", i$where, ")"),
    firstobs = if (!is.null(i$firstobs)) {
      paste0("firstobs=", format(i$firstobs, digits = 15L, scientific = FALSE, trim = TRUE))
    },
    obs = if (!is.null(i$obs)) {
      paste0("obs=", format(i$obs, digits = 15L, scientific = FALSE, trim = TRUE))
    },
    in_var = if (!is.na(i$in_var)) paste0("in=", i$in_var)
  )
  parts <- Filter(Negate(is.null), parts)
  if (length(parts)) paste0("(", paste(unlist(parts), collapse = " "), ")") else ""
}

# The values of the declared inputs as sas_data_step() takes them: `set`, a
# name; `merge`, the names with their options as data set texts.
ds_form_decl <- function(form) {
  txt <- vapply(
    form$inputs,
    function(i) paste0(i$name, ds_form_input_opts(i)),
    ""
  )
  if (form$kind == "set") list(set = txt, merge = NULL) else list(set = NULL, merge = txt)
}

# The arguments of the call in a script: data, set or merge (sas_dataset()
# for an IN= variable), by, end, dow.
ds_form_decl_args <- function(form) {
  ds <- lapply(form$inputs, function(i) {
    args <- list(i$name)
    if (!is.null(i$keep)) {
      args$keep <- rlang::call2("c", !!!as.list(i$keep))
    }
    if (!is.null(i$drop)) {
      args$drop <- rlang::call2("c", !!!as.list(i$drop))
    }
    if (!is.null(i$rename)) {
      vals <- lapply(names(i$rename), rlang::sym)
      names(vals) <- unname(i$rename)
      args$rename <- rlang::call2("c", !!!vals)
    }
    if (!is.null(i$where)) {
      args$where <- rlang::call2("sas_expr", i$where)
    }
    if (!is.null(i$firstobs)) {
      args$firstobs <- i$firstobs
    }
    if (!is.null(i$obs)) {
      args$obs <- i$obs
    }
    if (!is.na(i$in_var)) {
      args$in_var <- rlang::sym(i$in_var)
    }
    if (length(args) == 1L) {
      i$name
    } else {
      rlang::call2("sas_dataset", !!!args)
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
# (sas_macro_symget_num(), script_rt_probe.R) and the translation `lang` of its SAS
# text as resolved now: the same code once the reads are their values, c() of
# constants one vector on both sides and the NOTE places (`.at`) left out.
# The places of the text after a value on its line follow the value's
# length, so the translation (values and places of this run) is the code
# that runs (run.R).
ds_form_same_fn_values <- function(fn, lang) {
  a <- rlang::zap_srcref(body(fn))
  if (!any(c("sas_macro_symget_num", "sas_macro_symget") %in% all.names(a))) {
    return(FALSE)
  }
  identical(
    cg_unbrace_fn(rt_values_fold(a, TRUE)),
    cg_unbrace_fn(rt_values_fold(rlang::zap_srcref(lang[[3]]), FALSE))
  )
}

# `e` with each sas_macro_symget_num() and sas_macro_symget() call its value and each
# paste0() of strings one string (`read`), each c() of numeric constants one
# numeric vector and no `.at` argument.
rt_values_fold <- function(e, read) {
  if (!is.call(e)) {
    return(e)
  }
  head <- e[[1]]
  if (
    read &&
      (identical(head, as.name("sas_macro_symget_num")) ||
        identical(head, as.name("sas_macro_symget")))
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
  # KEEP=, DROP= and RENAME= of an output: sas_data_output()'s keep, drop
  # and rename
  if (
    any(vapply(
      step$outputs,
      function(o) length(setdiff(names(o$options), c("keep", "drop", "rename"))) > 0L,
      NA
    ))
  ) {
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
  got <- lapply(r$datasets, function(d) ds_form_input_norm(ds_form_input_fields(d)))
  sw <- ds_form_step_where(step)
  if (!is.null(sw)) {
    got <- lapply(got, function(i) {
      if (is.null(i$where_norm)) {
        i$where_norm <- sw$norm
      }
      i
    })
  }
  if (!identical(got, lapply(inputs, ds_form_input_norm))) {
    fail(paste0(
      toupper(kind),
      " reads ",
      paste(vapply(r$datasets, `[[`, "", "name"), collapse = " "),
      " with other data sets or data set options"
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
