# Program drivers: run a SAS program (macro processor -> parser -> executor),
# or translate it to R code.

# Add data frames to a session's WORK library. The metadata comes from the
# columns (meta_from_columns(): their SAS attributes, defaults where a column
# carries none) after the stamp rules (work_stamps()); a replaced member is
# checked against its old metadata (`attrs`, work_replace()). WORK keeps bare
# columns with lower-case names and padded character values; the metadata
# keeps the variable-name case. Nothing changes when one data frame fails.
session_add_work <- function(session, work, attrs = "error") {
  inputs <- prepare_work(work)
  if (length(inputs) == 0) {
    return(invisible(session))
  }
  store <- list()
  for (nm in names(inputs)) {
    df <- work_stamps(inputs[[nm]], nm)
    old_df <- get0(nm, envir = session$work, inherits = FALSE)
    old <- if (!is.null(old_df)) session$meta[[nm]]
    df <- work_replace(df, old, old_df, attrs, nm)
    m <- meta_from_columns(df)
    if (!is.null(m@sortedby)) {
      abort_unsupported(paste0(
        "the sasonr.sortedby attribute of `",
        nm,
        "` (sort information on a data frame is not checked yet)"
      ))
    }
    sv <- work_store_values(df, m, nm)
    store[[nm]] <- list(df = sv$df, meta = m, out = sv$out)
  }
  for (nm in names(store)) {
    session$meta[[nm]] <- store[[nm]]$meta
    assign(nm, store[[nm]]$df, envir = session$work)
    work_out_set(session, nm, store[[nm]]$df, store[[nm]]$out)
  }
  invisible(session)
}

# The result form of a member read in (engine_result()): the character
# columns whose values had no trailing blanks and no NA are, without their
# trailing blanks, the values as they came in; they are kept, with the stored
# data frame they belong to, so that the result of a member no step changed
# takes them instead of trimming the stored values again.  `out`: per column
# the values, or NULL.
work_out_set <- function(session, name, df, out) {
  if (length(out) && !all(vapply(out, is.null, logical(1)))) {
    session$work_out[[name]] <- list(df = df, cols = out)
    env_append_vec(session$work_out, ".queue", name)
  } else if (!is.null(session$work_out[[name]])) {
    rm(list = name, envir = session$work_out)
  }
  invisible()
}

# Release the kept values of members a step replaced or deleted (they hold
# the values as they came in), before each step (engine_exec_steps(), with
# sql_duck_sweep()).  Each call looks at `budget` kept members in turn: the
# work per step is constant; the list of members is rebuilt once per round.
# The result forms of work_out_member() (`wo = session$work_res`) are
# released the same way, so a replaced member's old version is not kept until
# the end of the submission.
work_out_sweep <- function(session, budget = 8L, wo = session$work_out) {
  q <- wo$.queue
  if (is.null(wo) || !length(q)) {
    return(invisible())
  }
  n <- length(q)
  pos <- wo$.pos %||% 1L
  for (i in seq_len(min(budget, n - pos + 1L))) {
    name <- q[[pos]]
    pos <- pos + 1L
    w <- wo[[name]]
    if (is.null(w)) {
      next
    }
    d <- get0(name, envir = session$work, inherits = FALSE)
    if (is.null(d) || !identical(rlang::obj_address(d), rlang::obj_address(w$df))) {
      rm(list = name, envir = wo)
    }
  }
  if (pos > n) {
    # (a round is over: the members still kept, for the next one)
    wo$.queue <- ls(wo)
    pos <- 1L
  }
  wo$.pos <- pos
  invisible()
}

# The member `d` (stored form) as the result gives it: character values
# without their trailing blanks; those of a member read in and unchanged since
# (the same data frame) are the values as they came in (work_out_set()).
# The result form is kept with the stored data frame it was made from
# (session$work_res): a later submission that left the member alone (the same
# data frame) takes it again, so a submission trims only the members it
# created or replaced, not all of WORK.  The entry holds the stored data
# frame itself, so its address cannot be reused by another object while the
# entry exists (an address match is the same object), and the data frame
# cannot change in place (the reference held here makes any change a copy).
work_out_member <- function(session, name, d) {
  r <- session$work_res[[name]]
  if (!is.null(r) && identical(rlang::obj_address(r$df), rlang::obj_address(d))) {
    return(r$out)
  }
  w <- session$work_out[[name]]
  out <- d
  if (is.null(w) || !identical(rlang::obj_address(w$df), rlang::obj_address(d))) {
    out <- chr_rtrim_cols(d)
  } else {
    for (j in which(vapply(d, is.character, NA, USE.NAMES = FALSE))) {
      out[[j]] <- if (is.null(w$cols[[j]])) chr_rtrim(d[[j]]) else w$cols[[j]]
    }
  }
  if (is.null(r)) {
    env_append_vec(session$work_res, ".queue", name)
  }
  session$work_res[[name]] <- list(df = d, out = out)
  out
}

# The R data frames given as WORK members: column names checked, column types
# converted (import_column()). Each column keeps its SAS attributes in the
# form col_attrs_set() writes (the format given to a converted date, datetime
# or time column when it carries none); the data frame keeps its data-frame
# attributes. Names keep their case; the stamp rules, the metadata and the
# stored values come next (session_add_work()).
prepare_work <- function(work) {
  if (length(work) == 0) {
    return(list())
  }
  if (is.null(names(work)) || any(!nzchar(names(work)))) {
    rlang::abort("`work` must be a named list of data frames.", class = "sasonr_error")
  }
  # SAS member names do not depend on case: `A` and `a` name one member
  low <- tolower(names(work))
  if (anyDuplicated(low)) {
    dup <- low[duplicated(low)][1]
    rlang::abort(
      c(
        paste0(
          "Data set WORK.",
          toupper(dup),
          " is given twice in `work` (",
          paste0("`", names(work)[low == dup], "`", collapse = ", "),
          ")."
        ),
        i = "Member names do not depend on case: give each member once."
      ),
      class = "sasonr_error"
    )
  }
  out <- lapply(seq_along(work), function(k) {
    nm <- names(work)[k]
    da <- df_attrs_get(work[[k]])
    df <- tibble::as_tibble(work[[k]])
    check_work_names(names(df), nm)
    foreign <- character()
    # the columns are replaced in the bare list (a tibble's `[[<-` checks the
    # whole data frame per column: time n^2 in the columns)
    df_at <- attributes(df)
    df <- unclass(df)
    for (j in seq_along(df)) {
      raw <- df[[j]]
      # a plain `format` attribute (fmtr: an sprintf string, a function or an
      # fmt object) is not a SAS format: never read, dropped, and named
      if (!is.null(attr(raw, "format", exact = TRUE))) {
        foreign <- c(foreign, names(df)[j])
        attr(raw, "format") <- NULL
      }
      imp <- import_column(raw, names(df)[j], nm)
      a <- col_attrs_get(raw, names(df)[j])
      a$format <- a$format %||% imp$format
      a$type <- NULL
      df[[j]] <- col_attrs_set(imp$x, a)
    }
    attributes(df) <- df_at
    if (length(foreign)) {
      rlang::inform(
        paste0(
          "Column",
          if (length(foreign) > 1L) "s",
          " ",
          paste(foreign, collapse = ", "),
          " of `",
          nm,
          "` carr",
          if (length(foreign) > 1L) "y" else "ies",
          " a `format` attribute (as fmtr writes), which is not read: it is ignored. ",
          "A format is read from the format.sas or haven_meta attribute."
        ),
        class = c("sasonr_attr_foreign", "sasonr_message")
      )
    }
    df_attrs_set(df, da)
  })
  names(out) <- tolower(names(work))
  out
}

# The stamp rules (sasonr.var) of a data frame's columns: a column stamped for
# another variable that is still in the data frame is a copy (its attributes
# are removed); the only column claiming a variable that is gone is a rename
# (kept and re-stamped, with a message); several columns claiming a variable
# that is gone fail loud.
work_stamps <- function(df, member) {
  cols <- names(df)
  low <- tolower(cols)
  stamp <- vapply(
    df,
    function(x) tolower(attr(x, "sasonr.var", exact = TRUE) %||% NA_character_),
    "",
    USE.NAMES = FALSE
  )
  foreign <- !is.na(stamp) & stamp != low
  for (j in which(foreign & stamp %in% low)) {
    df[[j]] <- col_attrs_set(df[[j]], list())
  }
  claim <- foreign & !(stamp %in% low)
  for (v in unique(stamp[claim])) {
    js <- which(claim & stamp == v)
    if (length(js) > 1L) {
      sasonr_abort(
        paste0(
          "columns ",
          paste(toupper(cols[js]), collapse = ", "),
          " of `",
          member,
          "` carry the attributes of ",
          toupper(v),
          ", which is not in the data frame: remove them from all columns but one"
        ),
        "sasonr_attr_inherited"
      )
    }
    attr(df[[js]], "sasonr.var") <- low[js]
    rlang::inform(
      paste0(
        "Column ",
        cols[js],
        " of `",
        member,
        "` carries the attributes of ",
        toupper(v),
        "; taken as a rename of ",
        toupper(v),
        "."
      ),
      class = "sasonr_attr_rename"
    )
  }
  df
}

# Whether a column carries no SAS attributes at all (case D of the stamp rules).
col_attrs_none <- function(x) {
  a <- col_attrs_get(x)
  is.null(a$label) &&
    is.null(a$format) &&
    is.null(a$informat) &&
    is.null(a$length) &&
    is.null(a$var)
}

# Replacing a WORK member (`old`: its metadata, `old_df`: its stored values):
# columns without attributes take the defaults ("columns"), the old metadata
# of the same variable ("keep"), or fail loud when the old variable had a
# format, informat, label or a length other than the default ("error").
work_replace <- function(df, old, old_df, mode, member) {
  if (is.null(old) || identical(mode, "columns")) {
    return(df)
  }
  low <- tolower(names(df))
  lost <- character()
  for (j in seq_along(df)) {
    v <- low[j]
    k <- match(v, old@names)
    if (is.na(k) || !col_attrs_none(df[[j]])) {
      next
    }
    olen <- old@lengths[[k]]
    if (identical(mode, "keep")) {
      if (!identical(old@types[[k]], col_storage_type(df[[j]]))) {
        sasonr_abort(
          paste0(
            "column ",
            names(df)[j],
            " of `",
            member,
            "` has another type than variable ",
            toupper(v),
            " of WORK.",
            toupper(member),
            "; its attributes cannot be kept"
          ),
          "sasonr_attr_lost"
        )
      }
      df[[j]] <- col_attrs_set(
        df[[j]],
        list(
          label = old@labels[[k]],
          format = old@formats[[k]],
          informat = old@informats[[k]],
          length = if (!is.null(olen) && !is.na(olen)) olen,
          var = v
        )
      )
      next
    }
    deflen <- if (identical(old@types[[k]], "char")) {
      descriptor_default(chr_rtrim(old_df[[v]]))
    } else {
      8L
    }
    if (
      !is.null(old@formats[[k]]) ||
        !is.null(old@informats[[k]]) ||
        !is.null(old@labels[[k]]) ||
        (!is.null(olen) && !is.na(olen) && olen != deflen)
    ) {
      lost <- c(lost, names(df)[j])
    }
  }
  if (length(lost)) {
    sasonr_abort(
      paste0(
        "replacing WORK.",
        toupper(member),
        ": column",
        if (length(lost) > 1L) "s",
        " ",
        paste(toupper(lost), collapse = ", "),
        " carr",
        if (length(lost) > 1L) "y" else "ies",
        " no attributes, but the variable",
        if (length(lost) > 1L) "s",
        " had a format, informat, label or length; ",
        "pass attrs = \"keep\" to keep them or attrs = \"columns\" to use the columns as they are"
      ),
      "sasonr_attr_lost"
    )
  }
  df
}

# The stored form of an imported member: bare columns, lower-case names,
# character values padded to their length (a longer value fails loud),
# numbers with a length below 8 must be exact at that length.
work_store_values <- function(df, m, member) {
  out <- vector("list", length(df))
  too_long <- function(j, len) {
    work_input_abort(paste0(
      "column ",
      names(df)[j],
      " of `",
      member,
      "` has a value longer than its length ",
      len
    ))
  }
  cols <- lapply(seq_along(df), function(j) {
    v <- m@names[j]
    x <- df[[j]]
    attributes(x) <- NULL
    len <- m@lengths[[j]]
    # plain ASCII values without NA: one pass over the distinct values checks
    # them, pads them and tells whether any has trailing blanks (as
    # sas_as_char() would, which finds the same distinct values)
    d <- if (identical(m@types[[j]], "char") && !anyNA(x)) chr_distinct(x)
    if (!is.null(d)) {
      if (any(nchar(d$u) > len)) {
        too_long(j, len)
      }
      if (!any(endsWith(d$u, " "))) {
        out[[j]] <<- x
      }
      p <- char_pad_ascii(d$u, len)
      return(if (is.null(p)) x else chr_distinct_map(d, p))
    }
    if (identical(m@types[[j]], "char")) {
      if (any(chr_bytes_set(x) > len, na.rm = TRUE)) {
        too_long(j, len)
      }
      return(sas_as_char(x, len))
    }
    if (len < 8L && !identical(sas_num_store(x, len), x)) {
      work_input_abort(paste0(
        "column ",
        names(df)[j],
        " of `",
        member,
        "` has a value that a length of ",
        len,
        " cannot store exactly"
      ))
    }
    x
  })
  list(df = tibble::new_tibble(stats::setNames(cols, m@names), nrow = nrow(df)), out = out)
}

work_input_abort <- function(msg) sasonr_abort(msg, "sasonr_input_error")

# Variable names of an R data frame: valid SAS names (at most 32 bytes,
# letters, digits and underscores, not starting with a digit), unique when
# case is ignored.
check_work_names <- function(nms, member) {
  bad <- nms[!grepl("^[A-Za-z_][A-Za-z0-9_]*$", nms) | nchar(nms, type = "bytes") > 32L]
  if (length(bad)) {
    work_input_abort(paste0(
      "column ",
      encodeString(bad[1], quote = "\""),
      " of `",
      member,
      "` is not a valid variable name (at most 32 letters, digits or underscores, not starting with a digit)"
    ))
  }
  low <- tolower(nms)
  dup <- unique(low[duplicated(low)])
  if (length(dup)) {
    work_input_abort(paste0(
      "columns ",
      paste(nms[low == dup[1]], collapse = " and "),
      " of `",
      member,
      "` differ only by case; variable names ignore case"
    ))
  }
  invisible()
}

# One R column as a SAS variable: list(x, format), `x` a bare character or
# double vector, `format` the format given to a converted date, datetime or
# time column (NULL otherwise). Character and double columns are taken as they
# are, integer columns as doubles; Date, POSIXct (time zone UTC) and hms
# columns are converted to SAS date, datetime and time values when every value
# converts exactly; haven_labelled columns give their underlying values
# (tagged NA as special missing values, in plain double columns too). Every
# other column type fails loud.
import_column <- function(x, col, member) {
  what <- paste0("column ", col, " of `", member, "`")
  if (inherits(x, "haven_labelled")) {
    x <- vctrs::vec_data(x)
    attributes(x) <- NULL
    # the tag of a tagged NA lives in its bits, so it survives the above
    x <- haven_tagged_missing(x)
    if (is.character(x) || is.double(x)) return(list(x = x))
  }
  # a format the column already carries wins (resolved later, as a FORMAT
  # statement would be)
  given <- function() col_attrs_get(x, col)$format
  if (inherits(x, "Date")) {
    f <- given()
    return(list(
      x = import_shift(unclass(x), 3653, what, "date"),
      format = f %||% sas_fmt("date9.")
    ))
  }
  if (inherits(x, "POSIXct")) {
    tz <- attr(x, "tzone", exact = TRUE)
    if (!identical(tz, "UTC")) {
      work_input_abort(paste0(
        what,
        " is a date-time in time zone ",
        encodeString(tz %||% "", quote = "\""),
        "; datetime values have no time zone: convert it to UTC first"
      ))
    }
    f <- given()
    return(list(
      x = import_shift(unclass(x), 315619200, what, "date-time"),
      format = f %||% sas_fmt("datetime19.")
    ))
  }
  if (inherits(x, "hms")) {
    if (!identical(attr(x, "units", exact = TRUE), "secs")) {
      work_input_abort(paste0(what, " is a time whose units are not seconds"))
    }
    f <- given()
    return(list(
      x = import_shift(unclass(x), 0, what, "time"),
      format = f %||% sas_fmt("time8.")
    ))
  }
  if (is.object(x)) {
    cls <- class(x)[1]
    hint <- if (is.factor(x)) {
      "; a factor's codes are not its values: convert it with as.character() first"
    } else {
      ""
    }
    work_input_abort(paste0(
      what,
      " has the R class <",
      cls,
      ">, which is neither character nor numeric",
      hint
    ))
  }
  if (is.character(x)) {
    return(list(x = x))
  }
  if (is.double(x)) {
    # a plain double may hold haven's tagged NA too (labelled columns lose
    # their class in many data frame operations): the same special missing
    # values as a haven_labelled column gives
    if (anyNA(x)) {
      x <- haven_tagged_missing(x)
    }
    return(list(x = x))
  }
  if (is.integer(x)) {
    return(list(x = as.double(x)))
  }
  if (is.logical(x)) {
    # an all-missing logical column whose SAS type is given (sasonr.type)
    type <- attr(x, "sasonr.type", exact = TRUE)
    if (all(is.na(x)) && (identical(type, "char") || identical(type, "num"))) {
      return(list(
        x = if (type == "char") rep(NA_character_, length(x)) else rep(NA_real_, length(x))
      ))
    }
    work_input_abort(paste0(
      what,
      " is logical; a data set has no logical type: convert it explicitly (as.numeric() or as.character())"
    ))
  }
  work_input_abort(paste0(
    what,
    " has the R type <",
    typeof(x),
    ">, which is neither character nor numeric"
  ))
}

# Values of a Date, POSIXct or hms column moved to the SAS origin
# (1960-01-01): every value must survive the shift exactly.
import_shift <- function(v, shift, what, kind) {
  v <- as.double(v)
  attributes(v) <- NULL
  ok <- is.na(v) | (is.finite(v) & (v + shift) - shift == v)
  if (!all(ok)) {
    work_input_abort(paste0(
      what,
      " has a ",
      kind,
      " value (",
      format(v[which(!ok)[1]], digits = 17L),
      ") that does not convert exactly"
    ))
  }
  out <- v + shift
  out[is.na(v)] <- NA_real_
  out
}

# An engine: the bookkeeping of one submission (steps translated, phase,
# syntax-check mode, ERRORs, the log and listing of this submission) against a
# SasSession (`eng$session`, session.R), which owns WORK, metadata, titles,
# macro tables, options and the diagnostic state.  `exec(text, line)` parses,
# translates and (optionally) runs one chunk of expanded text.
new_engine <- function(session, level, execute) {
  eng <- new.env(parent = emptyenv())
  eng$session <- session
  eng$ods_settings <- session$ods_settings %||% sas_ods_settings()
  eng$ods_dest <- session$ods_dest %||% sas_ods_dest()
  eng$level <- level
  eng$execute <- execute
  eng$steps <- list()
  log_engine_init(eng)
  # the page options at the start (the log page headers, log_paging.R)
  o <- session$options
  eng$page_init <- list(
    ps = o$pagesize,
    date = isTRUE(o$date),
    number = isTRUE(o$number),
    notes = !isFALSE(o$notes)
  )
  eng$listing <- character()
  eng$ods <- list()
  # the procedure outputs sent to the HTML destination (sas_ods_html())
  eng$html_env <- new.env(hash = TRUE, parent = emptyenv())
  eng$html_n <- 0L
  eng$sql_open <- FALSE
  eng$sql_opts <- list()
  proc <- MacroProcessor$new(symtab = session$symtab, macros = session$macros)
  ses <- proc$live
  eng$macro_proc <- proc
  eng$mses <- ses
  ad <- new_macro_ctx()
  ad$macro_proc <- proc
  session$rt$macro_ctx <- ad
  .active$macro_ctx <- ad
  ad$exec <- function(text, line, prov, dd = NULL) {
    # the macro-affected lines so far: a trigger later on the line of the
    # step's last statement (after `run;`) is marked only after the step
    # ran; the step's own text on that line is not changed by it
    eng$session$rt$macro_lines <- macro_lines_get(ad)
    # the source of the chunk's characters for the NOTE places on those
    # lines (log_place_check(); the line starts are found when first needed)
    eng$session$rt$place_src <- list(
      text = text,
      line = line,
      col = prov$col,
      pct = ses$pct_parts,
      # the macro places of the text a macro generated:
      # the reported column, the piece and the offset in the definition text
      mcol = prov$mcol,
      mpiece = prov$mpiece,
      moff = prov$moff
    )
    eng$session$rt$place_nl <- NULL
    eng$session$rt$place_lines <- NULL
    eng$chunk_no <- (eng$chunk_no %||% 0L) + 1L
    # the source of each character (macro.R code_sink(); err_macro_echo())
    eng$chunk_text <- text
    eng$chunk_prov <- prov
    # PROC DATASETS RUN groups (code_sink()): `cont` the chunk is a RUN group
    # of the active procedure, `open` the procedure stays active after it
    eng$dd_flags <- dd
    engine_exec(eng, text, line)
  }
  ad$on_step_options <- function(text, line) engine_step_options(eng, text, line)
  # the script (script.R): every change of a global macro variable that the
  # macro processor makes (script_macro_write())
  ad$on_global_write <- function(name) script_macro_write(eng, ses, name)
  # Narrow Gate 0 translation bookkeeping lives on engine eng, never on the macro session table;
  # installed only while translating (NULL when executing for run).
  ad$on_gate0_skip <- if (!execute) {
    function(w_use, a_l, b_l, mname) {
      eng$rt_gate0_lines <- union(eng$rt_gate0_lines %||% integer(), seq.int(a_l, b_l))
      eng$rt_gate0_macros <- union(eng$rt_gate0_macros %||% character(0L), mname)
      invisible()
    }
  } else {
    NULL
  }
  # whether the steps run (%SYSFUNC(EXIST) reads WORK)
  ad$executes <- execute
  ad$exist_members <- fn_exist_work_members(eng$session$work)
  # metadata for %SYSFUNC(OPEN/ATTRN/VARNUM) on a libref member (no rows)
  ad$on_ds_meta <- function(key, line = NULL) lib_member_info(eng$session, key, line)
  # sas_translate(): the macro variables known only at run time (mv_rt_read())
  ad$rt_vars <- if (!execute) character()
  ad$rt_prefixes <- character()
  ad$rt_touch_code <- FALSE
  ad$rt_touch_other <- FALSE
  ad$rt_probes <- list()
  ad$rt_probe_n <- 0L
  ad$on_dd_end <- function(line) engine_datasets_end(eng, line)
  ses$line <- 1L
  mv_frames_reset(ses)
  # the macro-place pieces of the submission: program
  # text is piece 0, the first call's text starts at 1
  ses$mp_piece <- 1L
  ses$call_place <- NULL
  # the macro-place tables cached per (macro, base column): mp_call()
  ad$mp_tab <- list()
  # the program lines the macro processor changed (mp_consumed())
  ad$ml_flag <- logical()
  ad$ml_undo <- list()
  ad$ml_cache <- NULL
  ses$pct_parts <- list()
  rt <- session$rt
  # PRXPARSE ids do not outlive a submission, nor the approximate features used
  # with sasonr.strict = FALSE (strict_gate())
  rt$prx <- list()
  rt$prx_cache <- list()
  log_approx_reset(rt)
  rt_reset(rt)
  # the accepted numeric precision, read once per submission (precision_level())
  rt$precision <- precision_option()
  # step-level NOTEs (data set sizes, observations read, missing values...)
  # and macro WARNINGs in the log; options(sasonr.step_notes = FALSE) turns them off
  eng$step_notes <- isTRUE(getOption("sasonr.step_notes", TRUE)) && !isTRUE(session$log_none)
  log_bind_callbacks(eng, rt, ses)
  eng
}

# The macro processor changed global macro variable `name` (its value now in
# the global symbol table; none: deleted) while it read program line
# `ses$line`.  A node of type "macro_set" records the change; the changes of
# one line in a row share one node.  The script sets the values with
# sas_macro_let() unless a node that runs the line through the macro
# processor again makes the change itself (script_macro_sets(), script.R): so every
# node sees the global macro variables of the run, also after a macro call
# inside a translated step or open code that shares its line with a step.
# `rt`: in sas_translate(), a value made from a value known only at run time.
script_macro_write <- function(eng, ses, name) {
  line <- as.integer(ses$line %||% NA_integer_)
  g <- ses$globals
  value <- if (exists(name, envir = g, inherits = FALSE)) get(name, envir = g, inherits = FALSE)
  ad <- mac_ctx()
  rt <- !is.null(ad$rt_vars) && identical(ad$rt_ctx, "let") && isTRUE(ad$rt_let_hit)
  n <- length(eng$script)
  last <- if (n) eng$script[[n]]
  if (!is.null(last) && identical(last$type, "macro_set") && identical(last$line, line)) {
    vars <- last$vars
  } else {
    vars <- new.env(parent = emptyenv())
    env_append(
      eng,
      "script",
      list(type = "macro_set", line = line, vars = vars, macro_stack = list())
    )
  }
  assign(name, list(value = value, rt = rt), envir = vars)
  invisible()
}


engine_exec <- function(eng, text, line) {
  if (!is.null(eng$check)) {
    return(engine_check_exec(eng, text, line))
  }
  # sas_translate(): a chunk whose text depends on run-time values is kept as
  # SAS text (script.R)
  # (or translated with run-time reads of such values, script_rt_probe.R)
  if (!eng$execute && (script_defer(eng, text, line) || script_defer_rt(eng, text, line))) {
    return(invisible())
  }
  # sas_translate(): the code CALL EXECUTE generates is only known at run time
  if (
    !eng$execute &&
      is.null(eng$check) &&
      script_has_call_execute(text) &&
      script_defer(
        eng,
        text,
        line,
        why = "the code CALL EXECUTE generates is known only at run time"
      )
  ) {
    return(invisible())
  }
  engine_exec_chunk(eng, text, line)
}

# engine_exec() after the checks of sas_translate() that keep a chunk as SAS
# text.
engine_exec_chunk <- function(eng, text, line) {
  # a macro-time ERROR stopped the macro in the middle of a step: the SAS step
  # stops with errors (it does not run); fail loud rather than run a step the
  # macro stopped in
  if (isTRUE(eng$chunk_prov$macro_error)) {
    abort_unsupported(
      "a macro-time ERROR stopped a DATA step in the middle (the step was not finished)",
      line
    )
  }
  # the program lines the engine takes in this chunk (script_coverage_check())
  env_append(
    eng,
    "chunk_lines",
    seq.int(as.integer(line), as.integer(line) + mp_count_nl(text))
  )
  if (!isTRUE(eng$skip_open_code)) {
    script_open_code(eng, text, line)
  }
  if (!eng$execute && isTRUE(eng$sql_seen)) {
    return(script_exec_after_sql(eng, text, line))
  }
  if (!identical(eng$on_error, "sas")) {
    return(engine_exec_steps_guarded(eng, text, line))
  }
  eng$phase <- "compile"
  eng$cur_step <- NULL
  # whether the script has a node for the current step (script_record_error())
  eng$cur_recorded <- FALSE
  # the first program line of the chunk (lines of a step parsed again after an ERROR)
  eng$chunk_line <- line
  # the last program line of the chunk (the source echo after an ERROR)
  eng$chunk_end <- log_chunk_last(text, line)
  n_err <- length(eng$step_errors)
  tryCatch(
    engine_exec_steps_guarded(eng, text, line),
    sasonr_syntax_error = function(e) engine_step_error(eng, e, text),
    sasonr_runtime_error = function(e) engine_step_error(eng, e, text)
  )
  # a step that stopped before the script had a node for it: its node runs it
  # again from its source (err_step_stopped())
  for (ev in eng$step_errors[seq_along(eng$step_errors) > n_err]) {
    if (!ev$recorded) script_record_error(eng, ev$text, ev$outputs, sql = ev$sql)
  }
  if (!isTRUE(eng$in_sql_step)) {
    log_open_code(eng)
  }
  invisible()
}

# The tokens of chunk `text` (lines counted from 1), NULL when it does not
# scan.  They are kept for the parse of the same chunk (chunk_tokens()) when
# the scan raised no condition, so a chunk is scanned once.
chunk_lex_first <- function(eng, text) {
  eng$chunk_lex <- NULL
  quiet <- TRUE
  tok <- tryCatch(
    withCallingHandlers(lex_tokens(text), condition = function(c) quiet <<- FALSE),
    error = function(e) NULL
  )
  if (quiet && !is.null(tok)) {
    eng$chunk_lex <- list(text = text, tok = tok)
  }
  tok
}

# The tokens of chunk `text` whose first line is program line `line`: those
# chunk_lex_first() kept for the same text, its lines moved, or a new scan.
chunk_tokens <- function(eng, text, line) {
  first <- as.integer(max(0L, line - 1L)) + 1L
  ck <- eng$chunk_lex
  eng$chunk_lex <- NULL
  if (!is.null(ck) && identical(ck$text, text)) {
    tok <- ck$tok
    tok$line <- tok$line + (first - 1L)
    return(tok)
  }
  lex_tokens(text, first)
}

# engine_exec_steps() with a walk that still recurses once per level of the
# program and runs out of R's evaluation stacks failing loud (the stack is
# unwound before the condition is raised).
engine_exec_steps_guarded <- function(eng, text, line) {
  # a step that ends with a condition the engine does not handle as a
  # stopped step leaves the session as it was before the step (step_undo();
  # a step stopped by an ERROR under on_error = "sas" follows errors.R)
  withCallingHandlers(
    tryCatch(engine_exec_steps(eng, text, line), stackOverflowError = function(e) {
      abort_unsupported(
        "program nesting deeper than sasonr supports (R's evaluation stack ran out)",
        eng$cur_step$line %||% line
      )
    }),
    error = function(e) {
      sas_kind <- inherits(e, c("sasonr_syntax_error", "sasonr_runtime_error"))
      if (!(identical(eng$on_error, "sas") && sas_kind)) {
        step_undo(eng)
      } else {
        # (a step stopped by an ERROR: the run reached its FILE output only
        # when the ERROR came at the end of the step; that output is written)
        eng$step_undo <- NULL
        step_files_commit(eng$session$rt)
      }
    }
  )
}

engine_exec_steps <- function(eng, text, line) {
  rt <- eng$session$rt
  # the state a step may go back to (step_commit.R): none before a step
  eng$step_undo <- NULL
  dd <- eng$dd_flags
  eng$dd_flags <- NULL
  # a RUN group of the active PROC DATASETS: its statements, with the options
  # of the PROC DATASETS statement
  dd_open <- if (isTRUE(dd$cont)) engine_datasets_open(eng, line)
  # a step a verb built from R arguments (spec 11) runs without parsing `text`
  # (its source, for the echo)
  prog <- eng$prog_override %||%
    parse_program(
      chunk_tokens(eng, text, line),
      resolved = TRUE,
      sql_open = eng$sql_open,
      recover = identical(eng$on_error, "sas"),
      dd_open = dd_open
    )
  eng$prog_override <- NULL
  eng$sql_open <- isTRUE(attr(prog, "sql_open"))
  # the last program line of each step (the source echo of the rich log views)
  ends <- log_step_ends(prog$steps, text, line)
  # the RUN; after the data lines of a DATALINES step belongs to that step
  if (!length(prog$steps) && log_step_tail_extend(eng, log_chunk_last(text, line), text)) {
    return(invisible())
  }
  for (k in seq_along(prog$steps)) {
    step <- prog$steps[[k]]
    # the steps of the program in the order the engine reached them and the
    # index of the step being translated: the compile-time analyses that look
    # at the earlier steps (WP-12 B: an_literal_values()); reset in
    # engine_program()
    env_append(cg_state, "prog_steps", step)
    cg_state$step_at <- length(cg_state$prog_steps)
    if (isTRUE(eng$proc_sc_pending)) {
      abort_unsupported(
        "a PROC step that runs on after an ERROR in a global statement (not supported)",
        eng$proc_sc_line %||% step$line
      )
    }
    eng$step_undo <- NULL
    rt$file_pending <- NULL
    # options(sasonr.timing = TRUE): a row of the timing table per step
    # (timing.R; NULL when the option is off)
    tm <- eng$timing
    if (!is.null(tm) && step$type %in% c("data", "proc", "sql")) {
      timing_open(tm, step)
    }
    # the DuckDB registrations of the WORK members the last step replaced or
    # deleted are released (sql_duck.R); a PROC SQL statement releases those
    # of the members it replaces or drops itself (sql_store(), DROP)
    if (!identical(step$type, "sql")) {
      sql_duck_sweep(eng$session)
    }
    work_out_sweep(eng$session)
    work_out_sweep(eng$session, wo = eng$session$work_res)
    # a PROC SORT or PRINT step runs as its R call gives it (proc_api.R)
    if (
      identical(step$type, "proc") &&
        (isTRUE(proc_api_name(step) %in% names(proc_api_spec)) ||
          identical(proc_api_name(step), "copy"))
    ) {
      step <- proc_ir_via_call(step)
    }
    if (length(mac_ctx()$ce_queue)) {
      abort_unsupported(
        "CALL EXECUTE in a DATA step that did not end normally (not supported)",
        step$line
      )
    }
    if (!is.null(eng$check)) {
      engine_check_step_seen(eng, step)
    }
    eng$phase <- "compile"
    # the AST of the step being compiled / run (errors.R derives from it what an ERROR leaves in WORK)
    eng$cur_step <- step
    eng$cur_recorded <- FALSE
    # the step index of the log events (a PROC SQL step counts from PROC SQL)
    if (step$type %in% c("data", "proc", "sql_begin")) {
      # a PROC SQL step without QUIT (or an open PROC DATASETS) ends here;
      # not the step a script's PROC SQL piece continues
      if (!(step$type == "sql_begin" && isTRUE(eng$session$sql_piece$cont))) {
        log_printed_note(eng)
      }
      log_step_start(eng, log_step_label(step), step$line, ends[k], tail = attr(ends, "tail")[[k]])
      # SYSINFO: set by PROC DATASETS (below), not known after other steps
      mac_auto_unknown(
        eng$mses,
        "sysinfo",
        paste0(log_step_label(step), " (SAS line ", step$line, ")")
      )
      # a step of text generated by CALL EXECUTE: its echo line (engine_call_execute_drain())
      if (!is.null(eng$ce_echo)) {
        eng$ce_k <- eng$ce_k + 1L
        log_emit(eng, "put", text = eng$ce_echo[[eng$ce_k]], split = FALSE)
      }
      if (!is.null(dl <- log_step_datalines(step))) {
        log_source_skip(eng, dl$line_no)
      }
      if (!is.null(step$block_errors)) {
        engine_block_errors(eng, step)
      }
      eng$in_sql_step <- step$type == "sql_begin"
    } else {
      # global statements between steps are open code; a PROC SQL step lasts until QUIT
      if (step$type == "global" && !isTRUE(eng$in_sql_step)) {
        log_open_code(eng)
      }
      if (step$type == "sql_end") {
        eng$in_sql_step <- FALSE
      }
      log_source_read(eng, ends[k])
    }
    if (isTRUE(eng$sc_pending) && step$type != "global") {
      # after an ERROR in a global statement syntax-check mode starts at the
      # next step, here a DATA step (also DATA _NULL_, also with a TITLE
      # statement in between; engine_global_error()), unless OPTIONS
      # NOSYNTAXCHECK came in between; after a DATA step that ended with an
      # exception (engine_step_exception()) the same, here a DATA step that
      # creates a data set
      exc <- eng$sc_pending_what %||% ""
      if (identical(exc, "exception_null")) {
        abort_unsupported(
          "a step after a DATA _NULL_ step that ended with an exception (not supported)",
          step$line
        )
      }
      proc_sc <- step$type == "proc" && !identical(exc, "exception")
      if (step$type != "data" && !proc_sc) {
        abort_unsupported(
          paste0(
            "a PROC step after ",
            if (identical(exc, "exception")) {
              "a DATA step that ended with an exception"
            } else {
              "an ERROR in a global statement"
            },
            " (supported: a DATA step)"
          ),
          step$line
        )
      }
      if (proc_sc) {
        # a PROC step after an ERROR in a global statement:
        # the step runs; when it stops with an ERROR, engine_step_error() writes
        # the syntax-check NOTE after the stopped NOTE.  A PROC step that runs
        # on is not implemented (the flag stays set; the loop top stops).
        eng$sc_pending <- FALSE
        eng$proc_sc_pending <- TRUE
        eng$proc_sc_line <- step$line
      } else {
        if (identical(exc, "exception") && (isTRUE(step$null) || !length(step$outputs))) {
          abort_unsupported(
            "a DATA _NULL_ step after a DATA step that ended with an exception (supported: a DATA step that creates a data set)",
            step$line
          )
        }
        eng$sc_pending <- FALSE
        if (!isTRUE(eng$session$options$nosyntaxcheck)) {
          # the NOTE is the first thing the step writes: after its lines
          # (left out under NONOTES)
          log_boundary(eng)
          if (isTRUE(eng$session$options$notes)) {
            log_emit(eng, id = "step.syntax_check")
          }
          eng$syntax_check <- TRUE
        }
      }
    }
    if (isTRUE(eng$syntax_check) && isTRUE(eng$sql_noexec) && step$type %in% c("data", "proc")) {
      abort_unsupported(
        "a PROC SQL step in syntax-check mode that ends without QUIT (not supported)",
        step$line
      )
    }
    if (length(eng$ods_settings@ods_output) > 0 && step$type %in% c("data", "proc", "sql_begin")) {
      # an ODS OUTPUT request for the PROC PRINT table at a PROC PRINT step
      # is not supported (PROC PRINT does not support the ODS OUTPUT statement)
      if (
        step$type == "proc" &&
          step$name == "print" &&
          any(vapply(
            eng$ods_settings@ods_output,
            function(rq) identical(tolower(rq$object[1]), "print"),
            TRUE
          ))
      ) {
        abort_unsupported(
          "ODS OUTPUT of the table Print in a PROC PRINT step (not supported)",
          step$line
        )
      }
      # ODS OUTPUT requests apply to the next PROC step (a DATA step leaves them
      # pending): PROC MEANS, PROC TABULATE, or PROC PRINT of an existing data set with one
      # request (the WARNING "not created", ods_output.R)
      ok_print <- step$type == "proc" &&
        step$name == "print" &&
        length(eng$ods_settings@ods_output) == 1L &&
        length(eng$ods_settings@ods_output[[1]]$object) == 1L &&
        length(step$options$data$options) == 0L &&
        !is.null(step$options$data$name %||% eng$session$last) &&
        exists(
          tolower(step$options$data$name %||% eng$session$last),
          envir = eng$session$work,
          inherits = FALSE
        )
      ok <- step$type == "data" ||
        (step$type == "proc" && step$name %in% c("means", "tabulate", "freq")) ||
        ok_print
      if (!ok || isTRUE(eng$syntax_check)) {
        abort_unsupported(
          paste0(
            "ODS OUTPUT requests at ",
            if (step$type == "data") {
              "a DATA step"
            } else {
              paste("PROC", toupper(if (step$type == "sql_begin") "sql" else step$name))
            },
            if (isTRUE(eng$syntax_check)) " in syntax-check mode",
            " (supported: PROC MEANS, PROC TABULATE, PROC FREQ, PROC PRINT with one request, a DATA step in between)"
          ),
          step$line
        )
      }
    }
    if (step$type %in% c("global", "sql_begin", "sql", "sql_end")) {
      script_record(eng, step, text, line)
    }
    if (step$type == "global") {
      if (identical(step$kind, "filename_noref")) {
        step$quote <- engine_quote_at(text, line, step)
      }
      engine_global(eng, step)
      next
    }
    if (step$type == "sql_begin") {
      eng$sql_opts <- step$options
      # ODS PROCLABEL lasts for this procedure step (sql_html_output())
      eng$sql_proclabel <- eng$ods_settings@proclabel
      eng_set_ods_settings(eng, proclabel = NULL)
      eng$sql_mono_carry <- FALSE
      if (!is.null(step$error)) {
        # a syntax ERROR in the PROC SQL statement: PROC SQL sets NOEXEC and
        # checks the statements that follow
        if (!identical(eng$on_error, "sas")) {
          resignal(step$error)
        }
        engine_step_error(eng, step$error, text, sql = TRUE)
        next
      }
      if (isTRUE(eng$syntax_check)) {
        # sasonr models PROC SQL in syntax-check mode as follows: as with
        # NOEXEC no statement runs, SQLOBS and SQLRC are 0, the step ends
        # "stopped" with SYSERR 1012
        if (isTRUE(eng$session$options$notes)) {
          log_emit(eng, id = "sql.noexec")
        }
        eng$sql_noexec <- TRUE
      }
      next
    }
    if (step$type == "sql_end") {
      log_page_sql_quit(eng, step$line)
      if (isTRUE(eng$sql_noexec)) {
        # (under NOSYNTAXCHECK, or already in syntax-check mode, the step
        # ends the same way for every ERROR)
        if (
          "other" %in%
            eng$sql_error_kind &&
            !isTRUE(eng$syntax_check) &&
            !isTRUE(eng$session$options$nosyntaxcheck)
        ) {
          abort_unsupported(
            "whether this PROC SQL ERROR starts syntax-check mode (not supported)",
            step$line
          )
        }
        # (NONOTES leaves out the NOTEs)
        if (isTRUE(eng$session$options$notes)) {
          log_emit(eng, id = "step.stopped")
        }
        eng$sql_noexec <- FALSE
        if (
          "run" %in%
            eng$sql_error_kind &&
            !isTRUE(eng$syntax_check) &&
            !isTRUE(eng$session$options$nosyntaxcheck)
        ) {
          if (isTRUE(eng$session$options$notes)) {
            log_emit(eng, id = "step.syntax_check")
          }
          eng$syntax_check <- TRUE
        }
        eng$sql_error_kind <- NULL
        # a step that stopped: SYSERR is 1012 (also without syntax-check mode)
        err_set_macro(eng, syserr = 1012)
      }
      # (a script's PROC SQL piece whose step goes on: its QUIT is not SAS's)
      if (!isTRUE(eng$session$sql_piece$open)) {
        log_printed_note(eng)
      }
      next
    }
    if (step$type == "sql") {
      log_page_sql_stmt(eng, step$stmt)
      sql_tables <- NULL
      if (!is.null(step$stmt$error)) {
        # a syntax ERROR in a RESET statement is handled like one in the PROC SQL
        # statement
        if (isTRUE(eng$syntax_check)) {
          abort_unsupported("a RESET option ERROR in syntax-check mode", step$line)
        }
        if (!identical(eng$on_error, "sas")) {
          resignal(step$stmt$error)
        }
        engine_step_error(eng, step$stmt$error, text, sql = TRUE)
        next
      }
      if (isTRUE(eng$sql_noexec) || isTRUE(eng$syntax_check)) {
        # the checks SAS still makes under NOEXEC (sql_noexec_check())
        sql_tables <- sql_session_tables(eng)
        chk <- if (isTRUE(eng$sql_noexec)) sql_noexec_check(eng, step$stmt, sql_tables)
        # (a table that does not exist: the ERROR follows the whole statement)
        if (isTRUE(chk$sql_missing) || isTRUE(chk$sql_at_end)) {
          chk$sas_line <- eng$chunk_end
        }
        if (!is.null(chk)) {
          if (!identical(eng$on_error, "sas")) {
            resignal(chk)
          }
          engine_step_error(eng, chk, text, sql = TRUE)
          next
        }
        if (isTRUE(eng$sql_noexec) && isTRUE(eng$session$options$notes)) {
          log_emit(eng, id = "sql.not_executed")
        }
        if (isTRUE(eng$syntax_check)) {
          sql_session_status(eng, 0, 0)
        }
        next
      }
      eng$steps <- c(
        eng$steps,
        list(c(
          untranslated_code(paste("PROC SQL", toupper(step$stmt$kind)), step$line),
          list(
            level = "SQL",
            reasons = "PROC SQL",
            line = step$line,
            outputs = character(),
            meta = list()
          )
        ))
      )
      eng$phase <- "sql"
      if (eng$execute) {
        sql_adapter_step(eng, step$stmt, sql_tables)
      } else {
        # sas_translate(): the layouts of the tables the statement makes
        # (sql_layout.R), kept with the step
        eng$steps[[length(eng$steps)]]$meta <- sql_layout_adapter(eng, step$stmt)
      }
      if (!is.null(tm)) {
        timing_mark(tm, "log")
      }
      next
    }
    # the members of permanent libraries the step reads (library.R)
    eng$meta_before <- NULL
    if (step$type %in% c("data", "proc")) {
      lib_prepare(eng, step)
      if (!is.null(tm)) {
        timing_mark(tm, "read")
      }
    }
    # syntax-check mode: PROC CONTENTS runs on (OUT= with 0 observations below)
    if (isTRUE(eng$syntax_check)) {
      eng$check_tr <- NULL
      if (!engine_check_step(eng, step)) {
        # in the script the verb of the step checks it again (syntax-check
        # mode carries over between the verbs)
        node <- script_record(eng, step, text, line, eng$check_tr)
        eng$script[[node]]$check <- TRUE
        next
      }
    }
    if (step$type == "proc" && step$name == "copy") {
      for (t in step$titles) {
        engine_global(eng, t)
      }
      eng$steps <- c(
        eng$steps,
        list(c(
          untranslated_code("PROC COPY", step$line),
          list(
            level = "PROC",
            reasons = "PROC COPY",
            line = step$line,
            outputs = character(),
            meta = list()
          )
        ))
      )
      script_record(eng, step, text, line)
      if (eng$execute) {
        rt_reset(rt)
        log_boundary(eng)
        engine_copy(eng, step)
        if (!is.null(tm)) {
          timing_mark(tm, "execute")
        }
      }
      next
    }
    if (step$type == "proc" && step$name == "datasets") {
      for (t in step$titles) {
        engine_global(eng, t)
      }
      eng$steps <- c(
        eng$steps,
        list(c(
          untranslated_code("PROC DATASETS", step$line),
          list(
            level = "PROC",
            reasons = "PROC DATASETS",
            line = step$line,
            outputs = character(),
            meta = list()
          )
        ))
      )
      script_record(eng, step, text, line)
      eng$dd_proc <- NULL
      if (!isTRUE(dd$cont)) {
        eng$dd_line <- NULL
      }
      if (eng$execute) {
        rt_reset(rt)
        datasets_modify_split(eng, step)
        log_boundary(eng)
        found <- engine_datasets(eng, step)
        if (!is.null(tm)) {
          timing_mark(tm, "execute")
        }
        # SYSINFO after a RUN group of PROC DATASETS (not PROC APPEND or DELETE)
        if (found && is.null(step$origin)) mac_set_sysinfo(eng$mses, "0")
      }
      # PROC DATASETS stays active after a RUN group that ends with RUN
      # (code_sink()): the options of its PROC statement for the next group
      if (is.null(step$origin) && isTRUE(dd$open)) {
        eng$dd_line <- eng$dd_line %||% step$line
        eng$dd_proc <- list(options = step$options, opt_text = step$opt_text)
      } else {
        log_printed_note(eng)
      }
      next
    }
    form_exprs <- NULL
    # the metadata of the step's inputs (a re-run is translated with it, not
    # with the metadata of its outputs, step_commit.R)
    meta_in <- lib_step_meta(eng$session, step)
    if (step$type == "proc") {
      for (t in step$titles) {
        engine_global(eng, t)
      }
      engine_check_last_view(eng, step)
      tr <- translate_proc(step, eng$session$meta, eng$session$last)
      # the step of sas_proc_step(): its inputs as translated, before the
      # outputs replace the metadata and _LAST_ (proc_form_input())
      if (!is.null(eng$session$rt$proc_form) && proc_has_form(step$name)) {
        eng$session$rt$proc_form$input <- proc_form_input(step, eng$session$meta, eng$session$last)
      }
    } else {
      if (isTRUE(eng$session$options$notes)) {
        for (ln in step$minmax_lines) {
          log_emit(eng, id = "ds.minmax_op", src = ln)
        }
      }
      tr <- translate_step(step, meta_in, eng$level)
      # sas_data_step(): the step runs the code of the script
      if (!is.null(eng$override)) {
        tr$exprs <- eng$override
        # the procedure form (data_step_form.R) is vectorised code whatever
        # the level of the SAS text: a data error in a translated function
        # re-runs the text row by row
        tr$form <- isTRUE(eng$override_form)
        # a `.sas_src` that calls a macro: the declarations are checked
        # against the text the macro processor gave (data_step_form.R)
        if (tr$form && isTRUE(tr$exprs[[1]][[4]]$pending)) {
          tr$exprs[[1]][[4]] <- ds_form_spec_resolve(eng$session, tr$exprs[[1]][[4]], step)
        }
        # its function is the translation of the SAS text: the shell runs it
        # as sas_run() does (the stored names, the places of its NOTEs)
        if (tr$form && !is.null(tr$dsform)) {
          sp <- tr$exprs[[1]][[4]]
          if (ds_form_same_fn(sp$fn, tr$dsform$fn)) {
            sp$translated <- TRUE
            tr$exprs[[1]][[4]] <- sp
          } else if (
            isTRUE(eng$session$log_none) && ds_form_same_fn(sp$fn, tr$dsform$fn, places = FALSE)
          ) {
            # (a script without the log: the translation without its NOTE
            # places, script.R; it runs as the translation)
            sp$fn <- eval(tr$dsform$fn, asNamespace("sasonr"))
            sp$translated <- TRUE
            tr$exprs[[1]][[4]] <- sp
          } else if (ds_form_same_fn_values(sp$fn, tr$dsform$fn)) {
            # (macro variables read when the script runs: the translation
            # of the text as resolved now, codegen_form.R)
            sp$fn <- eval(tr$dsform$fn, asNamespace("sasonr"))
            sp$translated <- TRUE
            tr$exprs[[1]][[4]] <- sp
          }
        }
        # a function written (or edited) by hand runs as written: its SAS text
        # gives the echo and the declarations, never a row-by-row re-run
        tr$form_hand <- tr$form && !isTRUE(tr$exprs[[1]][[4]]$translated)
        # its merged messages without places (the SAS text is the echo only)
        if (tr$form_hand) {
          log_program_placeless(eng, echo = TRUE)
        }
        eng$override <- NULL
      } else if (!is.null(tr$dsform) && eng$execute) {
        # the declared-input form of the translation (codegen_form.R), the
        # code its script runs; the inputs' attributes before the step
        # replaces them
        form_exprs <- ds_form_exprs(eng$session, step, tr$dsform)
      }
    }
    # the metadata the step replaces, restored for an output data set that a
    # stopped step leaves as it was (meta_restore_kept())
    eng$meta_before <- lapply(
      stats::setNames(names(tr$meta), names(tr$meta)),
      function(nm) eng$session$meta[[nm]]
    )
    eng$data_before <- lapply(
      stats::setNames(tr$outputs, tr$outputs),
      function(nm) get0(nm, envir = eng$session$work, inherits = FALSE)
    )
    # the session as it was before the step (step_undo(); not when the
    # program is only translated, which keeps the metadata of the outputs)
    if (eng$execute) {
      eng$step_undo <- step_undo_point(eng$session, tr$outputs)
    }
    eng$session$meta[names(tr$meta)] <- tr$meta
    eng$session$unordered <- setdiff(eng$session$unordered, tr$outputs)
    if (length(tr$outputs) > 0) {
      session_set_last(eng$session, tr$outputs[length(tr$outputs)])
    }
    eng$steps <- c(eng$steps, list(tr))
    node <- script_record(eng, step, text, line, tr)
    if (!eng$execute) {
      next
    }
    if (length(tr$expect_cols)) {
      for (nm in tr$expect_data) {
        d <- eng$session$work[[nm]]
        if (!is.null(d)) {
          miss <- setdiff(tolower(tr$expect_cols), tolower(names(d)))
          if (length(miss)) {
            abort_unsupported(
              paste0(
                "the data set ",
                toupper(nm),
                " does not have the column ",
                toupper(miss[1]),
                " the translated step expects."
              ),
              step$line
            )
          }
        }
      }
    }
    if (!is.null(tm)) {
      timing_mark(tm, "translate")
    }
    if (step$type == "proc" && step$name == "format") {
      log_format_output(eng, step$defs)
    }
    # the step runs its declared-input form, as its script does (the record
    # keeps the translation's own code)
    # (the translation's own code: re-running the rows with a data error)
    tr_plain <- tr
    if (!is.null(form_exprs)) {
      tr$exprs <- form_exprs
      tr$form <- TRUE
    }
    vec <- step$type == "data" && (tr$level %in% c("L1", "L2") || isTRUE(tr$form))
    # the vectorised code may be re-run row by row from its SAS text
    rerun_ok <- vec && !isTRUE(tr$form_hand)
    eng$phase <- if (step$type == "data") "execute_data" else "execute"
    # PRXPARSE ids are numbered from 1 in each step, and a constant pattern
    # keeps the id of its call site (prx_site); the vectorised attempt may
    # take ids before a re-run, which starts from the same state
    rt$prx <- list()
    rt$prx_site <- list()
    # Vectorised code evaluates every IF/SELECT branch on every row, so a branch
    # that never runs can fail loud or raise a step exception: the step is re-run
    # row by row (L3), where only the taken branches run; a genuine unsupported
    # value or exception is raised there again.  A construct that is unsupported
    # whatever the values (sasonr_unsupported_construct) fails loud at once.
    sc_empty <- eng$sc_empty %||% character()
    eng$sc_empty <- NULL
    env <- tryCatch(
      engine_eval(eng, tr, stage = vec, empty = sc_empty),
      sasonr_step_exception = function(e) {
        if (rerun_ok) e else engine_step_exception(eng, step, tr, e)
      },
      sasonr_unsupported = function(e) {
        if (rerun_ok && !inherits(e, "sasonr_unsupported_construct")) e else resignal(e)
      }
    )
    branch <- vec && inherits(env, c("sasonr_unsupported", "sasonr_step_exception"))
    if (!branch && !is.environment(env)) {
      next
    }
    if (branch || (rerun_ok && (rt$err || isTRUE(rt$mv_rerun)))) {
      # A data error in vectorised code: re-run the step row by row (L3) so
      # that _ERROR_, the NOTEs and the PDV dump follow the row-by-row execution.
      # In an L1 step only the rows with an error are re-run (rerun_rows.R).
      # (the declared-input form flags a data error as a missing-value count
      # it cannot place: the rows are searched with the translation's code)
      form_run <- !is.null(form_exprs)
      rows_ok <- !branch && (form_run || !isTRUE(rt$mv_rerun))
      rt$prx <- list()
      rt$prx_site <- list()
      tr <- translate_step(step, meta_in, "L3")
      tr$reasons <- c(
        if (branch) {
          "unsupported value or step exception in vectorised code (re-run row by row)"
        } else {
          "data error at run time (re-run of the vectorised step)"
        },
        tr$reasons
      )
      eng$steps[[length(eng$steps)]] <- tr
      eng$script[[node]]$tr <- tr
      eng$script[[node]]$rerun <- TRUE
      env <- if (rows_ok) rerun_rows(eng, tr_plain, tr, known = !form_run)
      if (is.null(env)) {
        rt$prx <- list()
        rt$prx_site <- list()
        env <- tryCatch(engine_eval(eng, tr, stage = FALSE), sasonr_step_exception = function(e) {
          engine_step_exception(eng, step, tr, e)
        })
      }
      if (!is.environment(env)) next
    } else if (vec) {
      for (nm in tr$outputs) {
        assign(nm, env$work[[nm]], envir = eng$session$work)
      }
      # NOTEs that are not data errors (e.g. INPUT going to a new line)
      if (length(rt$notes) > 0 && isTRUE(eng$session$options$notes)) log_buffer_add(env, rt$notes)
    }
    if (!is.null(tm)) {
      timing_mark(tm, "execute")
      if (step$type == "data") timing_level(tm, tr$level)
    }
    # the end of the step (step_layer.R): the merge of a procedure result,
    # the end-of-step log, the listing, the destinations, SYSERR
    step_finish(eng, step, tr, env, sc_empty)
    if (!is.null(tm)) {
      timing_mark(tm, "log")
    }
    # the members of permanent libraries the step wrote (a member that
    # existed before a stopped step is kept, step_finish_kept())
    lib_flush(eng)
    if (!is.null(tm)) {
      timing_mark(tm, "write")
    }
    eng$meta_before <- NULL
    eng$data_before <- NULL
    # the step is committed: the external files of the run the engine kept
    # are written
    eng$step_undo <- NULL
    step_files_commit(rt)
    # the procedure form re-run from its SAS text: its function must have
    # given the same values (options(sasonr.check_form = TRUE))
    ds_form_check_rerun(eng$session)
    if (step$type == "data") engine_call_execute_drain(eng, step$line)
  }
  eng$step_undo <- NULL
  rt$file_pending <- NULL
  # what follows the chunk (%PUT, global statements) is open code
  if (!isTRUE(eng$in_sql_step)) {
    log_open_code(eng)
  }
  invisible()
}

# A line that CALL EXECUTE generated that is no DATA or PROC step:
# "NOTE: Line generated by the CALL EXECUTE routine.", the echo
# line with the marker under its first token, and ERROR 180-322 (the syntax
# check mode starts at the next step).
ce_generated_line <- function(eng, echo, text) {
  tok <- sas_lex(text)
  tok <- tok[tok$type != "semi", , drop = FALSE]
  if (!nrow(tok)) {
    abort_unsupported("CALL EXECUTE generated a line with no tokens")
  }
  ch <- if (tok$type[1] == "macro") "%" else tok$value[1]
  pos <- strrep(" ", 11L + tok$col[1])
  log_emit(
    eng,
    "note",
    text = "NOTE: Line generated by the CALL EXECUTE routine.",
    phase = "compile"
  )
  log_emit(
    eng,
    "put",
    text = c(echo, paste0(pos, strrep("_", nchar(ch))), paste0(pos, "180"), ""),
    phase = "compile",
    split = FALSE,
    gen_echo = TRUE
  )
  log_emit(
    eng,
    "error",
    text = "ERROR 180-322: Statement is not valid or it is used out of proper order.",
    phase = "compile"
  )
  eng$status <- "error"
  env_append_vec(
    eng,
    "errors",
    "CALL EXECUTE generated line: Statement is not valid or it is used out of proper order. (ERROR 180-322)"
  )
  if (is.null(eng$error_line)) {
    eng$error_line <- eng$src_line %||% NA_integer_
  }
  eng$sc_pending <- TRUE
  eng$sc_pending_what <- "unknown_stmt"
  err_set_macro(eng, syscc = 1012)
  if (!identical(eng$on_error, "sas")) {
    # on_error = "abort": the ERROR is not continued
    rlang::abort(
      "Syntax error: Statement is not valid or it is used out of proper order. (ERROR 180-322)",
      class = c("sasonr_syntax_error", "sasonr_error"),
      sas_line = eng$src_line %||% NULL
    )
  }
  invisible()
}

# CALL EXECUTE: after the DATA step the queued entries run one after the
# other.  "NOTE: CALL EXECUTE generated line." comes once; each step of entry
# N is echoed as `N` padded to 10, "+ " and the entry up to the end of that
# step, the part of the entry before the step written as blanks (one per
# character, a newline included).  Supported: entries made of DATA and PROC
# steps that each end with RUN; or QUIT;, on one line each, the echo within
# LINESIZE; steps without ERRORs.
engine_call_execute_drain <- function(eng, line) {
  ses <- eng$mses
  ad <- mac_ctx()
  if (isTRUE(ad$ce_queue_n <= 0L)) {
    return(invisible())
  }
  q <- as.character(unlist(ad$ce_queue, use.names = FALSE))
  ad$ce_queue <- list()
  ad$ce_queue_n <- 0L
  if (!is.null(eng$ce_echo) && eng$ce_k < length(eng$ce_echo) || isTRUE(eng$ce_more)) {
    abort_unsupported(
      "CALL EXECUTE in generated code with more generated code after it (not supported)",
      line
    )
  }
  # macro code that generated no text: only its macro statements took effect
  if (!any(nzchar(q))) {
    log_emit(eng, id = "call_execute.none", phase = "step_close")
    return(invisible())
  }
  # an entry without text keeps its number (the next one is echoed as 2 +)
  ls <- eng$session$options$linesize %||% 132L
  plans <- lapply(which(nzchar(q)), function(n) ce_entry_plan(q[[n]], n, ls, line, ses))
  log_emit(eng, id = "call_execute.generated", phase = "step_close")
  # the generated steps are not steps of the script (sas_script()): there the
  # DATA step queues the text again and the session runs it
  saved <- list(
    echo = eng$ce_echo,
    k = eng$ce_k,
    more = eng$ce_more,
    running = eng$session$rt$ce_running,
    script = eng$script
  )
  eng$session$rt$ce_running <- TRUE
  on.exit(
    {
      eng$script <- saved$script
      eng$session$rt$ce_running <- saved$running
      eng$ce_echo <- saved$echo
      eng$ce_k <- saved$k
      eng$ce_more <- saved$more
    },
    add = TRUE
  )
  for (n in seq_along(plans)) {
    p <- plans[[n]]
    eng$ce_more <- n < length(plans) || isTRUE(saved$more)
    n_err <- sum(vapply(eng$events, function(ev) identical(ev$kind, "error"), logical(1)))
    gen_error <- function(e) {
      abort_unsupported("an ERROR in code generated by CALL EXECUTE (not supported)", line)
    }
    if (isTRUE(p$line_err) || isTRUE(p$unresolved)) {
      if (n < length(plans) || isTRUE(saved$more)) {
        abort_unsupported(
          "a CALL EXECUTE generated line with more generated code after it (not supported)",
          line
        )
      }
      if (isTRUE(p$unresolved)) {
        mac_warn(paste0("Apparent invocation of macro ", toupper(p$name), " not resolved."))
      }
      ce_generated_line(eng, p$echo, p$text)
      next
    }
    if (isTRUE(p$macro)) {
      # one echo line for the entry; the steps its macro call generates have none
      eng$ce_echo <- NULL
      eng$ce_k <- 0L
      log_emit(eng, "put", text = p$echo, split = FALSE)
      tryCatch(
        {
          sink <- code_sink(ses)
          mp_scan(mp_src(p$text), ses, sink, mode = "code")
          sink$finish()
        },
        sasonr_syntax_error = gen_error,
        sasonr_runtime_error = gen_error
      )
    } else {
      eng$ce_echo <- p$echo
      eng$ce_k <- 0L
      # an ERROR in a generated step (on_error = "sas"): the step stops as in
      # the program, the queue goes on (one step per entry)
      step_err <- function(e) {
        if (!identical(eng$on_error, "sas") || length(p$echo) != 1L || eng$ce_k != 1L) {
          gen_error(e)
        }
        eng$ce_failed <- TRUE
        engine_step_error(eng, e, p$text)
      }
      eng$ce_failed <- FALSE
      tryCatch(
        engine_exec_steps(eng, p$text, max(1L, eng$src_line)),
        sasonr_syntax_error = step_err,
        sasonr_runtime_error = step_err
      )
    }
    if (
      (!isTRUE(eng$ce_failed) &&
        sum(vapply(eng$events, function(ev) identical(ev$kind, "error"), logical(1))) > n_err) ||
        (!isTRUE(p$macro) && eng$ce_k != length(p$echo))
    ) {
      abort_unsupported("an ERROR in code generated by CALL EXECUTE (not supported)", line)
    }
  }
  invisible()
}

# One CALL EXECUTE entry: its steps (start and end character), their echo
# lines and the text the engine runs (newlines between steps as blanks).
ce_entry_plan <- function(text, n, ls, line, ses) {
  bad <- function(what) {
    abort_unsupported(paste0("CALL EXECUTE text ", what, " (not supported)"), line)
  }
  if (any(mq_is_masked_cp(utf8ToInt(text)))) {
    # macro quoting (%NRSTR) kept a macro call for the time the entry runs:
    # the entry is echoed as it is and goes through the macro processor then
    # (supported: one macro call and nothing else)
    text <- mq_unmask(text)
    if (!grepl("^%[A-Za-z_][A-Za-z0-9_]*(\\([^()%&;]*\\))?$", text, perl = TRUE)) {
      bad("with macro quoting other than one macro call")
    }
    echo <- paste0(formatC(as.character(n), width = -10), "+ ", text)
    if (nchar(echo) > ls) {
      bad("whose echo line is longer than LINESIZE")
    }
    nm <- tolower(sub("^%([A-Za-z_][A-Za-z0-9_]*).*$", "\\1", text))
    # an undefined macro: the WARNING, then the call itself is the line that
    # ERROR 180-322 is about
    unresolved <- !exists(nm, envir = ses$macros, inherits = FALSE) &&
      !(nm %in% mac_builtin_functions)
    return(list(
      text = text,
      echo = echo,
      macro = TRUE,
      name = nm,
      unresolved = unresolved
    ))
  }
  if (grepl("[^\x20-\x7e\n]", text, perl = TRUE)) {
    bad("with characters other than printable ASCII and newlines")
  }
  tok <- tryCatch(sas_lex(text), error = function(e) bad("that does not scan"))
  if (!nrow(tok)) {
    bad("that does not scan")
  }
  body <- tok[tok$type != "semi", , drop = FALSE]
  if (nrow(body) && !(body$type[1] == "name" && tolower(body$value[1]) %in% c("data", "proc"))) {
    # a line that is no DATA or PROC step: ERROR 180-322 at its first token
    # (the 12-column BEST12. text of a numeric argument)
    if (
      body$type[1] %in%
        c("num", "macro") ||
        (body$type[1] == "name" && !tolower(body$value[1]) %in% sas_statement_words)
    ) {
      echo <- paste0(formatC(as.character(n), width = -10), "+ ", text)
      if (nchar(echo) > ls) {
        bad("whose echo line is longer than LINESIZE")
      }
      return(list(text = text, echo = echo, line_err = TRUE))
    }
    bad("with a statement outside a DATA or PROC step ending in RUN; or QUIT;")
  }
  if (tok$type[nrow(tok)] != "semi") {
    bad("that does not end with a semicolon")
  }
  lines <- strsplit(text, "\n", perl = TRUE)[[1]]
  line_at <- c(0L, cumsum(nchar(lines) + 1L))
  pos <- line_at[tok$line] + tok$col
  semi <- which(tok$type == "semi")
  first <- c(1L, utils::head(semi, -1L) + 1L)
  word <- ifelse(tok$type[first] == "name", tolower(tok$value[first]), "")
  steps <- list()
  open <- NULL
  for (i in seq_along(semi)) {
    w <- word[i]
    if (is.null(open)) {
      if (!w %in% c("data", "proc")) {
        bad("with a statement outside a DATA or PROC step ending in RUN; or QUIT;")
      }
      open <- c(start = pos[first[i]], proc = w == "proc")
    } else if (
      w %in%
        c("data", "proc", "datalines", "cards", "datalines4", "cards4", "parmcards", "parmcards4")
    ) {
      bad("with a step that does not end with RUN; or QUIT;, or with data lines")
    }
    if (w %in% c("run", "quit")) {
      steps[[length(steps) + 1L]] <- c(open[["start"]], pos[semi[i]])
      open <- NULL
    }
  }
  if (!is.null(open)) {
    bad("with a step that does not end with RUN; or QUIT;")
  }
  if (steps[[1]][1] != 1L) {
    bad("that starts with blanks")
  }
  echo <- lapply(steps, function(st) {
    body <- substr(text, st[1], st[2])
    if (grepl("\n", body)) {
      bad("with a newline inside a step")
    }
    ce_echo_wrap(
      paste0(formatC(as.character(n), width = -10), "+ ", strrep(" ", st[1] - 1L)),
      body,
      ls,
      bad
    )
  })
  list(text = gsub("\n", " ", text), echo = echo)
}

# The echo lines of one generated step: `head` ("N         + " and the blanks
# of the part of the entry before the step) and the step's text.  A line
# longer than LINESIZE breaks at the blank before the word that does not fit
# (the blank is dropped); the lines after it start in column 1.  A word
# longer than LINESIZE starts a new line and is cut every LINESIZE characters.
ce_echo_wrap <- function(head, body, ls, bad) {
  if (nchar(head) + nchar(body) <= ls) {
    return(paste0(head, body))
  }
  if (nchar(head) >= ls) {
    bad("whose echo line is longer than LINESIZE before its text")
  }
  words <- strsplit(body, " ", fixed = TRUE)[[1]]
  if (!length(words) || any(!nzchar(words))) {
    bad("with more than one blank in a row in an echo longer than LINESIZE")
  }
  out <- character()
  cur <- head
  sep <- ""
  for (w in words) {
    if (nchar(w) > ls) {
      out <- c(out, cur)
      while (nchar(w) > ls) {
        out <- c(out, substr(w, 1L, ls))
        w <- substr(w, ls + 1L, nchar(w))
      }
      if (!nzchar(w)) {
        bad("with a word whose length is a multiple of LINESIZE")
      }
      cur <- w
      sep <- " "
      next
    }
    if (nchar(cur) + nchar(sep) + nchar(w) <= ls) {
      cur <- paste0(cur, sep, w)
    } else {
      out <- c(out, cur)
      cur <- w
    }
    sep <- " "
  }
  c(out, cur)
}

# A PROC step that reads `_LAST_` when `_LAST_` is a PROC SQL view: sasonr
# reads views only in PROC SQL, so it fails loud.  Which of several ODS OUTPUT
# data sets of one step becomes `_LAST_` is not modelled: reading `_LAST_` after
# such a step fails loud.
engine_check_last_view <- function(eng, step) {
  if (
    isTRUE(eng$session$last_ods) &&
      is.null(step$options$data) &&
      step$name %in% c("sort", "print", "means", "summary", "freq", "transpose", "rank", "contents")
  ) {
    abort_unsupported(
      paste0(
        "PROC ",
        toupper(step$name),
        " reading _LAST_ after a step that wrote ODS OUTPUT data sets"
      ),
      step$line
    )
  }
  if (
    isTRUE(eng$session$last_view) &&
      is.null(step$options$data) &&
      step$name %in% c("sort", "print", "means", "summary", "freq", "transpose", "rank", "contents")
  ) {
    abort_unsupported(
      paste0(
        "PROC ",
        toupper(step$name),
        " reading _LAST_, the PROC SQL view WORK.",
        toupper(eng$session$last)
      ),
      step$line
    )
  }
}

# Syntax-check mode (after an ERROR, on_error = "sas"): the step is compiled
# but not run.  sasonr models that mode as follows:
#   * the global statements of a step run: TITLE in any PROC step, OPTIONS in
#     PROC DATASETS;
#   * a DATA step creates each new output data set with 0 observations and
#     the variables compiled; an existing one is not replaced ("not replaced
#     because this step was stopped"); _LAST_ names the new data set;
#   * PROC CONTENTS runs: its listing as usual, OUT= (new or existing) with 0
#     observations; it is run by the caller (TRUE is returned);
#   * PROC TRANSPOSE DATA= OUT= with only a VAR statement and a new OUT= data
#     set runs on its input with 0 observations (its OUT= has one observation
#     per VAR variable); run by the caller (TRUE is returned);
#   * PROC SORT OUT=, PROC FREQ TABLES OUT= and PROC APPEND BASE= create a new
#     data set with 0 observations and 0 variables, which becomes _LAST_; an
#     existing OUT= data set is "not replaced because new file is incomplete",
#     an existing BASE= is left alone;
#   * PROC MEANS (printing or not) stops: "stopped processing this step", an
#     OUTPUT OUT= data set as in a stopped step (new: 0 observations and 0
#     variables, "may be incomplete", it becomes _LAST_; existing: also "not
#     replaced because this step was stopped"), SYSERR 1012;
#   * PROC PRINT, printing PROC FREQ, PROC DELETE, PROC DATASETS DELETE / KILL
#     and an in-place PROC SORT change nothing, also not _LAST_;
# SYSERR is 3 after every step but PROC MEANS.  Other steps and forms (other
# forms of PROC TRANSPOSE, PROC FORMAT, PROC SUMMARY, several OUT= data sets,
# FREQ OUTPUT, data set options on OUT=, other DATASETS statements ...) fail
# loud.  PROC SQL: engine_exec_steps().
# Returns TRUE when the caller runs the step (PROC CONTENTS), FALSE otherwise.
engine_check_step <- function(eng, step) {
  unsupported <- function(what) {
    abort_unsupported(
      paste0(what, " in syntax-check mode (after an ERROR; not supported)"),
      step$line
    )
  }
  if (step$type == "proc") {
    if (step$name == "contents") {
      return(TRUE)
    }
    if (step$name == "transpose") {
      o <- step$options
      din <- o$data$name %||% ""
      ok <- setequal(names(o), c("data", "out")) &&
        !length(o$data$options) &&
        !length(o$out$options) &&
        nzchar(din) &&
        exists(din, envir = eng$session$work, inherits = FALSE) &&
        !exists(o$out$name, envir = eng$session$work, inherits = FALSE) &&
        !length(step$titles) &&
        all(vapply(step$stmts, function(x) identical(x$stmt, "var"), logical(1)))
      if (ok) {
        eng$sc_empty <- din
        return(TRUE)
      }
      # else: ID or VAR variables that the input data set does not have
      # (engine_check_transpose())
    }
    for (t in step$titles) {
      engine_global(eng, t)
    }
    # (an ERROR that translate_proc() finds follows the source line of its
    # statement: the boundary of the step's messages comes after it)
    if (step$name == "datasets") {
      log_boundary(eng)
    }
    exists_ds <- function(nm) exists(nm, envir = eng$session$work, inherits = FALSE)
    notes_on <- isTRUE(eng$session$options$notes) && eng$step_notes
    # an output data set: a new one gets 0 observations and 0 variables and
    # becomes _LAST_, an existing one is kept; `stopped`: as in a stopped step
    out_ds <- function(nm, stopped = FALSE) {
      # messages for the step as a whole
      n0 <- length(eng$events)
      on.exit(log_step_end_mark(eng, n0), add = TRUE)
      if (stopped) {
        log_emit(eng, id = "ds.incomplete", name = toupper(nm), nobs = 0L, nvar = 0L)
      } else if (notes_on) {
        log_emit(eng, id = "ds.created", name = toupper(nm), nobs = 0L, nvar = 0L)
      }
      if (exists_ds(nm)) {
        log_emit(
          eng,
          id = if (stopped) "ds.not_replaced_stopped" else "ds.not_replaced_incomplete",
          name = toupper(nm)
        )
        return(invisible())
      }
      engine_empty_dataset(
        eng,
        nm,
        descriptor_empty()
      )
      session_set_last(eng$session, nm)
    }
    syserr <- 3
    if (step$name == "transpose") {
      errs <- engine_check_transpose(eng, step)
      if (is.null(errs)) {
        unsupported(
          "this PROC TRANSPOSE (supported: DATA=, a new OUT= data set and a VAR statement)"
        )
      }
      for (x in errs) {
        log_emit(eng, "error", text = x$text, src = x$line, phase = "compile")
      }
      log_boundary(eng)
      if (isTRUE(eng$session$options$notes)) {
        log_emit(eng, id = "step.stopped")
      }
      out_ds(step$options$out$name, stopped = TRUE)
      err_set_macro(eng, syserr = 1012)
      return(FALSE)
    }
    if (step$name == "datasets") {
      if (identical(step$origin, "append")) {
        s <- step$stmts[[1]]
        if (length(s$base$options) || length(s$data$options) || !exists_ds(s$data$name)) {
          unsupported("this PROC APPEND")
        }
        if (!exists_ds(s$base$name)) out_ds(s$base$name)
      } else if (!identical(step$origin, "delete")) {
        for (s in step$stmts) {
          if (identical(s$type, "global")) {
            engine_global(eng, s)
          } else if (!s$stmt %in% c("delete", "run")) {
            unsupported(paste("PROC DATASETS statement", toupper(s$stmt)))
          }
        }
        bad <- setdiff(
          names(step$options),
          c("nolist", "noprint", "kill", "nowarn", "nodetails", "details", "force")
        )
        if (length(bad)) unsupported(paste("PROC DATASETS option", toupper(bad[1])))
      }
    } else if (step$name == "report") {
      # PROC REPORT: no variable is looked up; the step stops
      if (!is.null(step$options$out)) {
        unsupported("PROC REPORT OUT=")
      }
      log_boundary(eng)
      if (isTRUE(eng$session$options$notes)) {
        log_emit(eng, id = "step.stopped")
      }
      syserr <- 1012
    } else {
      tr <- translate_proc(step, eng$session$meta, eng$session$last)
      log_boundary(eng)
      eng$check_tr <- tr
      outs <- tr$outputs
      if (length(outs) > 1L) {
        unsupported(paste0("PROC ", toupper(step$name), " with several output data sets"))
      }
      if (step$name == "sort") {
        # in place: nothing happens
        if (!is.null(step$options$out)) {
          if (length(step$options$out$options)) {
            unsupported("PROC SORT with data set options on OUT=")
          }
          out_ds(outs)
        }
      } else if (step$name == "freq") {
        if (any(vapply(step$stmts, function(x) identical(x$stmt, "output"), logical(1)))) {
          unsupported("PROC FREQ OUTPUT")
        }
        if (any(vapply(step$stmts, function(x) length(x$opts$out$options) > 0, logical(1)))) {
          unsupported("PROC FREQ with data set options on OUT=")
        }
        if (length(outs)) out_ds(outs)
      } else if (step$name == "means") {
        if (
          any(vapply(
            step$stmts,
            function(x) identical(x$stmt, "output") && length(x$out$options) > 0,
            logical(1)
          ))
        ) {
          unsupported("PROC MEANS with data set options on OUT=")
        }
        if (isTRUE(eng$session$options$notes)) {
          log_emit(eng, id = "step.stopped")
        }
        if (length(outs)) {
          out_ds(outs, stopped = TRUE)
        }
        syserr <- 1012
      } else if (step$name != "print") {
        unsupported(paste0("PROC ", toupper(step$name)))
      }
    }
    err_set_macro(eng, syserr = syserr)
    return(FALSE)
  }
  tr <- translate_step(step, lib_step_meta(eng$session, step), eng$level)
  eng$check_tr <- tr
  log_boundary(eng)
  old <- vapply(
    tr$outputs,
    function(nm) exists(nm, envir = eng$session$work, inherits = FALSE),
    logical(1)
  )
  if (any(old)) {
    if (length(tr$outputs) > 1L) {
      unsupported("a DATA step with several output data sets, one of them existing,")
    }
  }
  for (nm in tr$outputs) {
    m <- tr$meta[[nm]]
    vars <- m@names
    if (isTRUE(eng$session$options$notes) && eng$step_notes) {
      log_emit(eng, id = "ds.created", name = toupper(nm), nobs = 0L, nvar = length(vars))
    }
    if (old[[nm]]) {
      log_emit(eng, id = "ds.not_replaced_stopped", name = toupper(nm))
    } else {
      engine_empty_dataset(eng, nm, m)
    }
  }
  # _LAST_: the new output data set; an existing one leaves it
  if (length(tr$outputs) && !any(old)) {
    session_set_last(eng$session, tr$outputs[length(tr$outputs)])
  }
  err_set_macro(eng, syserr = 3)
  FALSE
}

# PROC TRANSPOSE in syntax-check mode whose ID or VAR statements name
# variables that the DATA= data set does not have: "Variable X not found."
# after the line of each statement, one per variable (list(line, text)).
# NULL (not modelled): other options or statements, a BY variable that is
# not found, a variable list other than names, or no variable not found.
engine_check_transpose <- function(eng, step) {
  o <- step$options
  din <- o$data$name %||% ""
  out <- o$out$name %||% ""
  if (
    !all(names(o) %in% c("data", "out", "prefix")) ||
      !nzchar(din) ||
      !nzchar(out) ||
      length(o$data$options) ||
      grepl(".", din, fixed = TRUE) ||
      grepl(".", out, fixed = TRUE) ||
      !exists(din, envir = eng$session$work, inherits = FALSE)
  ) {
    return(NULL)
  }
  d <- get(din, envir = eng$session$work, inherits = FALSE)
  have <- tolower(eng$session$meta[[din]]@names %||% names(d))
  errs <- list()
  for (s in step$stmts) {
    if (!isTRUE(s$stmt %in% c("by", "id", "var"))) {
      return(NULL)
    }
    if (s$stmt == "by") {
      if (!is.character(s$vars) || length(setdiff(tolower(s$vars), have))) {
        return(NULL)
      }
      next
    }
    ok <- vapply(s$items, function(it) identical(it$kind, "name") && is.character(it$name), NA)
    if (!all(ok)) {
      return(NULL)
    }
    for (v in vapply(s$items, `[[`, "", "name")) {
      if (!tolower(v) %in% have) {
        errs[[length(errs) + 1L]] <- list(
          line = s$line,
          text = paste0("ERROR: Variable ", toupper(v), " not found.")
        )
      }
    }
  }
  if (!length(errs)) NULL else errs
}

# Numeric variables stored with LENGTH < 8 keep only the first bytes of the
# IEEE 754 value (the mantissa is truncated when the observation is written).
engine_store_numlen <- function(eng, outputs) {
  for (nm in outputs) {
    m <- eng$session$meta[[nm]]
    d <- get0(nm, envir = eng$session$work, inherits = FALSE)
    if (is.null(m) || is.null(d)) {
      next
    }
    short <- m@names[which(m@types == "num" & m@lengths < 8L)]
    short <- intersect(short, names(d))
    if (length(short) == 0) {
      next
    }
    for (v in short) {
      d[[v]] <- sas_num_store(d[[v]], m@lengths[[match(v, m@names)]])
    }
    assign(nm, d, envir = eng$session$work)
  }
}

# Evaluate generated code; with `stage = TRUE` output data sets go to a scratch
# copy of WORK (the caller commits them) and run-time NOTEs are discarded.
engine_eval <- function(eng, tr, stage = FALSE, empty = character()) {
  rt <- eng$session$rt
  rt_reset(rt)
  # the facts of the step's reads (notes.R, rt_read_open())
  rt$read_static <- tr$read_static
  # the external files the run writes wait for the engine to keep the run
  # (step_commit.R); a new run drops what an earlier one queued
  rt$file_pending <- list()
  env <- new.env(parent = asNamespace("sasonr"))
  # `empty`: data sets the step reads with 0 observations (a staged copy)
  if (stage || length(empty)) {
    env$work <- work_stage(eng$session$work, empty)
  } else {
    env$work <- eng$session$work
  }
  log_buffer_init(env)
  env$.lst <- character()
  env$.ods <- list()
  env$.meta <- list()
  env$.symtab <- eng$mses
  env$.titles <- eng$ods_settings@titles
  env$.title_segs <- eng$ods_settings@title_segs
  # the settings of the step (settings.R): the snapshot a PROC step passes to
  # its procedure (sas_rt_proc())
  env$.settings <- step_settings(eng$session, eng$ods_settings)
  if (!is.null(eng$override_vars) && length(eng$override_vars)) {
    list2env(eng$override_vars, envir = env)
  }
  # a DATA step runs its language objects (its text is for display only);
  # PROC code is still built as text
  run <- if (!is.null(tr$exprs)) {
    cg_exec(tr$exprs)
  } else {
    as.expression(rlang::parse_exprs(paste(tr$code, collapse = "\n")))
  }
  # The program path's step runner: a vectorised DATA step writes with
  # sas_data_output() into a recorder bound here, and its BY order is checked
  # by the data set reader (sas_rt_ds()) with the spec bound here.  The declared
  # input form has its own shell (ds_form_exec()), which does both.
  rec <- NULL
  if (!isTRUE(tr$form) && !identical(tr$level, "L3") && !is.null(tr$exprs)) {
    rec <- ds_rec_new(tr$outputs)
    old_rec <- ds_rec_poke(rec)
    on.exit(ds_rec_poke(old_rec), add = TRUE, after = FALSE)
  }
  by <- if (!isTRUE(tr$form)) (eng$override_by %||% tr$by) else NULL
  if (
    !is.null(by) &&
      is.null(by$reads) &&
      !is.null(tr$by) &&
      !is.null(tr$by$reads)
  ) {
    by$reads <- tr$by$reads
  }
  if (
    !is.null(by) &&
      is.null(by$lens) &&
      !is.null(tr$by) &&
      !is.null(tr$by$lens) &&
      identical(by$vars, tr$by$vars)
  ) {
    by$lens <- tr$by$lens
  }
  old_by <- ds_ctx_state$by
  if (!is.null(by) && length(by$vars)) {
    ds_ctx_state$by <- by
    on.exit(ds_ctx_state$by <- old_by, add = TRUE, after = FALSE)
  }
  # a fail-loud condition raised without a SAS line (by a function or format
  # that the generated code calls) and the calls on the stack when it was
  # signalled: the error path maps them to the statement (nothing runs while
  # no condition is signalled)
  unlined <- NULL
  value <- tryCatch(
    withCallingHandlers(eval(run, envir = env), sasonr_unsupported = function(e) {
      if (!has_sas_line(e)) unlined <<- list(cnd = e, calls = sys.calls())
    }),
    error = function(e) {
      # surface a sasonr condition wrapped by dplyr (e.g. raised inside mutate())
      p <- e
      while (!is.null(p) && !inherits(p, "sasonr_error")) {
        p <- p$parent
      }
      if (!is.null(p)) {
        if (!is.null(unlined) && !has_sas_line(p) && identical(p, unlined$cnd)) {
          p <- cnd_at_line(p, stmt_line_of_calls(unlined$calls, tr$stmt_code))
        }
        resignal(p)
      }
      resignal(e)
    }
  )
  if (!stage && length(rt$notes) > 0) {
    # NONOTES leaves out the NOTEs, not the ERRORs and WARNINGs (sas_rt_err_sync())
    log_buffer_add(env, if (rt_notes_on()) rt$notes else rt$notes[!startsWith(rt$notes, "NOTE")])
    rt$notes <- character()
  }
  if (!is.null(rec) && rec$n > 0L) {
    x <- if (is.data.frame(env$.df)) env$.df else value
    res <- ds_rec_result(rec, x)
    for (nm in tr$outputs) {
      o <- res$outputs[[nm]]
      if (!is.null(o)) {
        env$work[[nm]] <- ds_prog_output(o, nm)
      }
    }
  }
  env
}

# The SAS line of the statement whose generated code made one of `calls`
# (sys.calls() when a condition was signalled), innermost call first.
# `stmts`: list(line, code) per statement (translate_step()).  A call found in
# the code of several statements counts only where no other of them nests in
# it, and gives a line only when those statements share one; else the next
# call out is tried.  NULL when no call gives a line.  Error path only.
stmt_line_of_calls <- function(calls, stmts) {
  if (!length(stmts)) {
    return(NULL)
  }
  heads <- lapply(stmts, function(st) st$code[[1]])
  for (k in rev(seq_along(calls))) {
    cl <- calls[[k]]
    attr(cl, "srcref") <- NULL
    hit <- which(vapply(stmts, function(st) lang_contains(st$code, cl), NA))
    if (length(hit) > 1L) {
      # drop a statement that holds the code of another hit (a DO or IF block)
      outer <- vapply(
        hit,
        function(i) {
          any(vapply(setdiff(hit, i), function(j) lang_contains(stmts[[i]]$code, heads[[j]]), NA))
        },
        NA
      )
      hit <- hit[!outer]
    }
    lines <- unique(vapply(stmts[hit], `[[`, 0L, "line"))
    if (length(lines) == 1L) {
      return(lines)
    }
  }
  NULL
}

# Does the language object `x` occur in `code` (a list of language objects or
# values)?  Walked with an explicit stack.
lang_contains <- function(code, x) {
  # (the empty argument of a formal list, `function(.df)`, is no value: it
  # is left out, a variable bound to it cannot be read)
  no_empty <- function(k) {
    k[!vapply(seq_along(k), function(i) identical(k[[i]], quote(expr = )), NA)]
  }
  stack <- no_empty(as.list(code))
  n <- length(stack)
  while (n > 0L) {
    y <- stack[[n]]
    n <- n - 1L
    if (identical(y, x)) {
      return(TRUE)
    }
    if (is.call(y) || is.pairlist(y) || (is.list(y) && !is.object(y))) {
      kids <- no_empty(as.list(y))
      m <- length(kids)
      if (m) {
        if (n + m > length(stack)) {
          length(stack) <- 2L * (n + m)
        }
        stack[n + seq_len(m)] <- kids
        n <- n + m
      }
    }
  }
  FALSE
}

# The HTML output is centred unless the program set NOCENTER (the listing's
# default is NOCENTER, new_session_options()).

# Update the submission's ODS settings value and mirror it on the session so
# settings written before an error carry over like direct session field writes.
eng_set_ods_settings <- function(eng, ...) {
  value <- ods_settings_set(eng$ods_settings, ...)
  eng$ods_settings <- value
  s <- eng$session
  s$ods_settings <- value
  invisible(value)
}

# Update the submission's ODS destination value and mirror it on the session
# so destination changes made before an error carry over across submissions.
eng_set_ods_dest <- function(eng, value) {
  eng$ods_dest <- value
  s <- eng$session
  s$ods_dest <- value
  invisible(value)
}

engine_global <- function(eng, g) {
  if (g$kind == "libname") {
    ok <- if (g$engine == "XPORT") {
      # (a file the engine is to write may not exist yet; its directory must)
      !dir.exists(g$path) && (file.exists(g$path) || dir.exists(dirname(g$path)))
    } else {
      dir.exists(g$path)
    }
    if (!ok && g$engine == "V9") {
      # a folder that does not exist: the libref is assigned all the same
      # (its members do not exist), SYSLIBRC -70008
      eng$session$libs[[g$ref]] <- list(
        engine = g$engine,
        path = g$path,
        readonly = isTRUE(g$readonly),
        missing = TRUE
      )
      lib_drop_members(eng$session, g$ref)
      log_emit(eng, id = "lib.not_exist", ref = toupper(g$ref))
      mv_global_set(eng$mses, "syslibrc", "-70008")
      return(invisible())
    }
    if (!ok) {
      abort_unsupported(
        paste0(
          "LIBNAME ",
          toupper(g$ref),
          " with a physical path that does not exist (",
          g$path,
          ")"
        ),
        g$line
      )
    }
    eng$session$libs[[g$ref]] <- list(
      engine = g$engine,
      path = g$path,
      readonly = isTRUE(g$readonly)
    )
    lib_drop_members(eng$session, g$ref)
    mv_global_set(eng$mses, "syslibrc", "0")
    log_emit(eng, id = "lib.assigned", ref = toupper(g$ref))
    log_emit(eng, id = "lib.engine", engine = g$engine)
    phys <- lib_physical_lines(g$path)
    if (!phys$known) {
      env_append(eng, "page_lib_unknown", g$line)
    }
    if (length(phys$lines) == 1L) {
      log_emit(eng, id = "lib.path", path = phys$lines)
    } else {
      log_emit(eng, id = "lib.path_head")
      for (piece in phys$lines) {
        log_emit(eng, id = "lib.path_cont", piece = piece)
      }
    }
  }
  if (g$kind == "libname_clear") {
    if (is.null(eng$session$libs[[g$ref]])) {
      abort_unsupported(
        paste0("LIBNAME ", toupper(g$ref), " CLEAR of a libref that is not assigned"),
        g$line
      )
    }
    eng$session$libs[[g$ref]] <- NULL
    lib_drop_members(eng$session, g$ref)
    # (SYSLIBRC after CLEAR is not known: a later reference fails loud)
    mv_global_del(eng$mses, "syslibrc")
    log_emit(eng, id = "lib.deassigned", ref = toupper(g$ref))
  }
  if (g$kind == "filename") {
    eng$session$filerefs[[g$ref]] <- g$path
    # SYSFILRC: 0 when the file or directory exists, 1 when it does not, also
    # when its directory does not
    mv_global_set(eng$mses, "sysfilrc", if (file.exists(g$path)) "0" else "1")
  }
  if (g$kind == "filename_noref") {
    q <- g$quote %||% abort_unsupported("FILENAME with a quoted name and no physical path", g$line)
    if (eng$step_notes) {
      log_emit(eng, id = "filename.no_assign", quote = q, name = g$text)
    }
    mv_global_set(eng$mses, "sysfilrc", "-20004")
  }
  if (g$kind == "options") {
    o <- eng$session$options
    if (!is.null(g$ls)) {
      o$linesize <- g$ls
      log_source_ls(eng, g$end_line %||% g$line, g$ls)
    }
    # the positive and negative forms apply in the order written: the last one
    # wins
    for (opt in g$opts) {
      switch(
        opt,
        notes = o$notes <- TRUE,
        nonotes = o$notes <- FALSE,
        syntaxcheck = o$nosyntaxcheck <- FALSE,
        nosyntaxcheck = o$nosyntaxcheck <- TRUE,
        sqlremerge = o$nosqlremerge <- FALSE,
        nosqlremerge = o$nosqlremerge <- TRUE,
        center = {
          o$center <- TRUE
          o$center_set <- TRUE
        },
        nocenter = {
          o$center <- FALSE
          o$center_set <- TRUE
        },
        mprint = o$mprint <- TRUE,
        nomprint = o$mprint <- FALSE,
        date = o$date <- TRUE,
        nodate = o$date <- FALSE,
        number = o$number <- TRUE,
        nonumber = o$number <- FALSE,
        source = log_source_option(eng, g$end_line %||% g$line, TRUE),
        nosource = log_source_option(eng, g$end_line %||% g$line, FALSE),
        byline = o$byline <- TRUE,
        nobyline = o$byline <- FALSE
      )
    }
    if (!is.null(g$vals$missing)) {
      o$missing <- g$vals$missing
    }
    # the page setup of printed destinations (ODS RTF fails loud under it)
    if (!is.null(g$vals$orientation)) {
      o$landscape <- g$vals$orientation != "portrait"
    }
    if (isTRUE(g$vals$margins)) {
      o$margins_set <- TRUE
    }
    macro_apply_options(eng$session, g)
    if (!is.null(g$ps)) {
      o$pagesize <- g$ps
    }
    if (!is.null(g$formdlim)) {
      o$formdlim <- g$formdlim
    }
    log_page_options(eng, g$end_line %||% g$line)
  }
  if (g$kind == "ods_proclabel") {
    eng_set_ods_settings(eng, proclabel = g$label)
  }
  if (g$kind == "ods_trace") {
    eng_set_ods_settings(eng, ods_trace = isTRUE(g$on))
  }
  if (g$kind == "ods_html") {
    # a file of the HTML destination is written when it closes; checking or
    # translating a program (no execution) keeps the destination virtual and
    # writes no file
    d <- eng$ods_dest
    if (!isTRUE(g$open)) {
      d <- ods_dest_close_file(d, "html", execute = isTRUE(eng$execute))
    } else if (!is.null(g$file)) {
      d <- ods_dest_open_file(d, "html", file = g$file, line = g$line)
      eng_set_ods_dest(eng, d)
      log_emit(eng, id = "ods.html_body", file = g$file)
    }
    eng_set_ods_dest(eng, ods_dest_set_open(d, "html", isTRUE(g$open)))
  }
  if (g$kind == "ods_rtf") {
    if (isTRUE(g$open)) {
      d <- ods_dest_open_file(
        eng$ods_dest,
        "rtf",
        file = g$file,
        bodytitle = isTRUE(g$bodytitle),
        line = g$line
      )
      eng_set_ods_dest(eng, d)
      log_emit(eng, id = "ods.rtf_body", file = g$file)
    } else {
      # (no file when the program is only checked or translated)
      eng_set_ods_dest(
        eng,
        ods_dest_close_file(eng$ods_dest, "rtf", execute = isTRUE(eng$execute))
      )
    }
  }
  if (g$kind == "ods_output_close") {
    # `ods output close;`: the pending ODS OUTPUT requests are dropped
    eng_set_ods_settings(eng, ods_output = list())
  }
  if (g$kind == "ods_output") {
    eng_set_ods_settings(eng, ods_output = c(eng$ods_settings@ods_output, g$requests))
  }
  if (g$kind == "title") {
    eng_set_ods_settings(
      eng,
      titles = title_lines_set(eng$ods_settings@titles, g),
      titles_styled = title_styled_set(eng$ods_settings@titles_styled, g),
      title_segs = title_segs_set(eng$ods_settings@title_segs, g)
    )
  }
  if (g$kind == "footnote") {
    eng_set_ods_settings(
      eng,
      footnotes = title_lines_set(eng$ods_settings@footnotes, g),
      footnotes_styled = title_styled_set(eng$ods_settings@footnotes_styled, g),
      footnote_segs = title_segs_set(eng$ods_settings@footnote_segs, g)
    )
  }
  if (g$kind == "ods_escapechar") {
    esc <- if (is.null(g$char)) "" else g$char
    eng_set_ods_settings(eng, escapechar = esc)
  }
  if (g$kind == "ods_listing") {
    eng_set_ods_dest(eng, ods_dest_set_open(eng$ods_dest, "listing", isTRUE(g$open)))
  }
  if (g$kind == "ods_all_close") {
    ods_close_all(eng, g$line)
  }
  invisible()
}

# Accumulate HTML output pieces of steps in an environment keyed by sequence
# number so appending never copies earlier pieces (linear total work). Readers
# materialize the flat list once from keys 1..html_n.
eng_html_append <- function(eng, values) {
  nv <- length(values)
  if (nv == 0L) {
    return(invisible(NULL))
  }
  n0 <- eng$html_n %||% 0L
  chunk <- values
  names(chunk) <- as.character(seq.int(n0 + 1L, length.out = nv))
  list2env(chunk, envir = eng$html_env)
  eng$html_n <- n0 + nv
  invisible(NULL)
}

eng_html_values <- function(eng) {
  n <- eng$html_n %||% 0L
  if (n == 0L) {
    return(list())
  }
  unname(mget(as.character(seq_len(n)), envir = eng$html_env, inherits = FALSE))
}

# TITLE<n> / FOOTNOTE<n> `g` on the lines `cur`: lines 1..n-1 are kept
# (padded with blank lines), line n gets the text, the lines after it are
# cancelled; a statement without text cancels line n and the lines after it.
title_lines_set <- function(cur, g) {
  keep <- cur[seq_len(min(length(cur), g$level - 1L))]
  if (length(keep) < g$level - 1L) {
    keep <- c(keep, rep("", g$level - 1L - length(keep)))
  }
  # a TITLE statement with no quoted string cancels the line; an empty
  # quoted string is a title of its own (shown as one single quote)
  has_text <- isTRUE(g$quoted) || nzchar(g$text)
  out <- if (has_text) c(keep, if (nzchar(g$text)) g$text else "'") else keep
  while (length(out) > 0 && !nzchar(out[length(out)])) {
    out <- out[-length(out)]
  }
  out
}

# The J= segments of the lines 1..10 (parse_title_stmt()): TITLEn or
# FOOTNOTEn clears line n and the lines after it and sets line n.
title_segs_set <- function(cur, g) {
  cur <- c(cur %||% list(), vector("list", 10L))[1:10]
  cur[g$level:10] <- list(NULL)
  if ((isTRUE(g$quoted) || nzchar(g$text)) && !is.null(g$segs)) {
    cur[[g$level]] <- g$segs
  }
  cur
}

# Which of the lines 1..10 carry ODS format options (J=, H=, BOLD ...).
title_styled_set <- function(cur, g) {
  cur <- c(cur %||% logical(), rep(FALSE, 10L))[1:10]
  cur[g$level:10] <- FALSE
  cur[g$level] <- isTRUE(g$styled) && (isTRUE(g$quoted) || nzchar(g$text))
  cur
}

# ODS _ALL_ CLOSE: the LISTING and HTML destinations close, an open ODS HTML
# FILE= or ODS RTF document is written.
ods_close_all <- function(eng, line) {
  # the OUTPUT destination closes too: pending ODS OUTPUT requests end
  eng_set_ods_settings(eng, ods_output = list())
  if (!is.null(eng$ods_dest@html_file)) {
    engine_global(eng, list(type = "global", kind = "ods_html", open = FALSE, line = line))
  }
  if (!is.null(eng$ods_dest@rtf_file)) {
    engine_global(eng, list(type = "global", kind = "ods_rtf", open = FALSE, line = line))
  }
  eng_set_ods_dest(eng, ods_dest_set_open(eng$ods_dest, c("listing", "html"), FALSE))
  invisible()
}

# No destination receives procedure output: ODS _ALL_ CLOSE (or ODS LISTING
# CLOSE with ODS HTML CLOSE), no ODS HTML FILE= or RTF document open and no
# ODS OUTPUT request pending (the OUTPUT destination is open then).
ods_no_destination <- function(s) {
  d <- s$ods_dest
  !isTRUE(d@listing_open) &&
    !isTRUE(d@html_open) &&
    is.null(d@html_file) &&
    is.null(d@rtf_file) &&
    !length(s$ods_settings@ods_output)
}

# The quote character of the quoted string of global statement `g` (its
# `col`) in the chunk `text` that starts at program line `line`: ' or ", or
# NULL when the position does not hold one.
engine_quote_at <- function(text, line, g) {
  src <- strsplit(text, "\n", fixed = TRUE)[[1]]
  k <- g$line - line + 1L
  if (is.null(g$col) || k < 1L || k > length(src)) {
    return(NULL)
  }
  q <- substr(src[k], g$col, g$col)
  if (q %in% c("'", "\"")) q else NULL
}

# An OPTIONS statement inside a step takes effect when it is compiled, so the
# macro code after it in the same step runs under the new options (OPTIONS
# LINESIZE=MAX and NONOTES inside PROC DATASETS before and after a %SYSFUNC
# call that writes a NOTE, and LINESIZE=MAX inside PROC SQL).  sasonr
# runs the statements of a step when the step is complete (PROC DATASETS is
# the step that accepts OPTIONS; PROC SQL runs its statements one by one), so
# the code sink hands the statement over
# at its semicolon and the macro processor keeps the options of the step's
# OPTIONS statements so far (`step_opts`: LINESIZE and NOTES, what a macro-time
# NOTE depends on, mac_sysfunc()); the session options change when the step
# runs, as before.  Only the supported settings are kept: a statement with
# another LINESIZE= value or NOTES, or one that does not parse here, leaves
# them unknown (a macro-time NOTE then fails loud); the step reports a parse
# error when it runs.
engine_step_options <- function(eng, text, line) {
  ad <- mac_ctx()
  st <- tryCatch(
    parse_program(lex_tokens(text, max(0L, line - 1L) + 1L), resolved = TRUE)$steps,
    error = function(e) NULL
  )
  g <- if (length(st) == 1L) st[[1]] else NULL
  # the macro options (MINOPERATOR, MLOGIC ...) apply to the macro code after
  # the statement at once
  if (identical(g$kind, "options")) {
    macro_apply_options(eng$session, g)
  }
  if (isTRUE(ad$step_opts$unknown)) {
    return(invisible())
  }
  if (
    is.null(g) ||
      !identical(g$type, "global") ||
      !identical(g$kind, "options") ||
      (!is.null(g$ls) && g$ls != 256L) ||
      "notes" %in% g$opts
  ) {
    ad$step_opts <- list(unknown = TRUE, line = line)
    return(invisible())
  }
  o <- ad$step_opts %||%
    list(
      unknown = FALSE,
      linesize = eng$session$options$linesize,
      notes = isTRUE(eng$session$options$notes)
    )
  if (!is.null(g$ls)) {
    o$linesize <- g$ls
  }
  if ("nonotes" %in% g$opts) {
    o$notes <- FALSE
  }
  ad$step_opts <- o
  invisible()
}

# The code of a step that the engine runs itself (PROC SQL, PROC DATASETS):
# no R translation; evaluating it fails loud.
untranslated_code <- function(what, line) {
  disp <- list(rlang::call2("sas_rt_untranslated", what, as.integer(line)))
  list(
    exprs = disp,
    disp = disp,
    header = paste0(
      "# ",
      what,
      " (SAS line ",
      line,
      "): run by the sasonr engine, no R translation"
    )
  )
}

#' Stop: a step that has no R translation
#'
#' Translated code of a step that sasonr runs itself (PROC SQL, PROC
#' DATASETS) consists of this call: evaluating it outside [sas_run()] stops
#' with a condition of class `sasonr_unsupported`.
#' @param what The step ("PROC SQL CREATE", "PROC DATASETS").
#' @param line Its SAS line.
#' @export
#' @keywords internal
sas_rt_untranslated <- function(what, line) {
  abort_unsupported(paste0(what, " has no R translation: sasonr runs it in sas_run()"), line)
}

engine_program <- function(eng, code) {
  # the steps the engine reaches (cg_state$prog_steps, engine_exec_steps)
  cg_state$prog_steps <- list()
  cg_state$step_at <- NULL
  src_latin1_check(code)
  # %INCLUDE files inlined; their lines are not echoed (source_map.R)
  src <- src_include_expand(paste(src_utf8(code), collapse = "\n"))
  text <- src$text
  log_program(eng, text)
  if (any(src$level > 0L)) {
    log_source_skip(eng, which(src$level > 0L))
  }
  eng$include_level <- src$level
  sink <- code_sink(eng$mses)
  mp_scan(mp_src(src$run, line_of = TRUE), eng$mses, sink, mode = "code")
  sink$finish()
  if (isTRUE(eng$proc_sc_pending)) {
    abort_unsupported(
      "a PROC step that runs on after an ERROR in a global statement (not supported)",
      eng$proc_sc_line %||% NULL
    )
  }
  if (!isTRUE(eng$deferred)) {
    script_open_code(eng, "", length(eng$program$lines) + 1L, end = TRUE)
  }
  # (after ERROR 180-322 in open code a program may end there)
  # (a step exception at the end: its OBS=0 NOTE belongs to a next step that does not come)
  if (
    isTRUE(eng$sc_pending) &&
      !eng$sc_pending_what %in% c("unknown_stmt", "exception", "exception_null", "macro_error")
  ) {
    abort_unsupported(
      "the end of a program after an ERROR in a global statement (supported: a DATA step follows)"
    )
  }
  # (a translation that keeps steps as SAS text: those steps run, and write
  # their log, only with the script)
  partial <- isTRUE(eng$deferred) || isTRUE(eng$deferred_chunks)
  # the RTF file is written when the destination closes; a program that
  # leaves it open would write no file here
  if (!partial && !is.null(eng$ods_dest@rtf_file)) {
    abort_unsupported("an ODS RTF destination that the program does not close (ODS RTF CLOSE;)")
  }
  if (!partial && !is.null(eng$ods_dest@html_file)) {
    abort_unsupported(
      "an ODS HTML FILE= destination that the program does not close (ODS HTML CLOSE;)"
    )
  }
  # OPTIONS PAGESIZE= also pages the log (log_paging.R): the plan of its page
  # headers, kept with the program of the submission for the log views
  if (!partial) {
    # a PROC SQL step without QUIT ends with the program
    log_printed_note(eng)
    # (sas_translate(): the script needs no page headers; its run pages its
    # own log)
    if (eng$execute) {
      log_page_finish(eng)
    }
  }
  invisible(eng)
}

#' Translate a SAS program into R (tidyverse) code
#'
#' The macro processor runs first; steps are translated in order. Nothing is
#' executed, so macro variables created by CALL SYMPUT are not available to
#' later macro code (use [sas_run()] for that).
#'
#' @param code SAS source code.
#' @param work Named list of input data frames available as `WORK` data sets.
#' @param level `"auto"` (choose L1/L2/L3 per step) or `"L3"` (force row loops).
#' @return A `sasonr_translation` object; `$steps[[i]]$code` holds the R code.
#'
#' The code of a step calls base R, `dplyr::`/`tibble::` functions and the
#' run-time helpers that sasonr exports (documented as internal). It is
#' evaluated by [sas_run()] in an environment that holds `work` (an
#' environment with the WORK data sets as data frames), `.log` and `.lst`
#' (character vectors the step appends its log and listing lines to), `.meta`
#' (the variable attributes the step records), `.symtab` (the macro symbol
#' table) and `.titles` (the current TITLE lines), with the session of the
#' run bound for the log NOTEs and `_ERROR_`. Steps that sasonr runs itself
#' (PROC SQL, PROC DATASETS) have no R translation: their code is a call of
#' `sas_rt_untranslated()`, which stops with a condition of class
#' `sasonr_unsupported`.
#'
#' Option `sasonr.passes` selects the readability passes applied to the code
#' of vectorised DATA steps: `"by_first_value"` (a retained numeric variable
#' set only at `FIRST.` of a BY group from a column becomes one grouped value
#' per BY group) and `"unused_first_last"` (`FIRST.`/`LAST.` columns that no
#' later expression reads are not created). All are on by default;
#' `options(sasonr.passes = character())` turns them off. A pass rewrites
#' code only where the result is the same: the same WORK data sets and the
#' same log. [sas_run()] runs the code with the same passes.
#' @examples
#' tr <- sas_translate(
#'   "data b; set a; y = round(x, 0.1); run;",
#'   work = list(a = data.frame(x = c(1.25, 2.35)))
#' )
#' tr
#' @export
sas_translate <- function(code, work = list(), level = c("auto", "L3")) {
  level <- rlang::arg_match(level)
  session <- SasSession$new()
  session_add_work(session, work)
  on.exit(session$close(), add = TRUE)
  macro_session_local_options(session)
  eng <- new_engine(session, level, execute = FALSE)
  # restore the binding first, then bind (an interrupt in between leaves nothing bound)
  old <- .active$session
  on.exit(sas_rt_active(old), add = TRUE)
  sas_rt_active(session)
  eng$dynamic <- script_dynamic(code)
  # in a program that can depend on run-time values, macro code that fails
  # without them ends the translation: the rest is deferred (script.R)
  tryCatch(
    engine_program(eng, code),
    sasonr_macro_interleave_defer = function(e) {
      ses <- eng$mses
      mv_frames_reset(ses)
      ad <- mac_ctx()
      ad$rt_touch_other <- TRUE
      ad$rt_touch_line <- max(1L, as.integer(e$sas_line %||% 1L))
      eng$script_inv <- max(1L, as.integer(e$sas_line %||% 1L))
      eng$deferring_interleave <- TRUE
      out <- script_defer_rest(eng, e)
      eng$deferring_interleave <- FALSE
      out
    },
    sasonr_runtime_error = function(e) script_defer_rest(eng, e),
    sasonr_syntax_error = function(e) script_defer_rest(eng, e),
    sasonr_macro_eval_error = function(e) {
      token_shape <- script_token_shape(code)
      if (!is.null(token_shape) && identical(token_shape$kind, "eval_missing")) {
        abort_unsupported(
          "an open-code %EVAL expression with a missing operand (the script cannot express the syntax-check mode yet)",
          token_shape$line
        )
      }
      resignal(e)
    }
  )
  tr <- structure(
    list(
      steps = eng$steps,
      script = script_raw(
        eng$script,
        "translation",
        tolower(names(work)),
        eng$program$lines,
        eng$chunk_lines,
        script_macro_defs_snapshot(eng$mses)
      )
    ),
    class = "sasonr_translation"
  )
  raw <- tr$script
  uncovered <- if (!is.null(raw$check)) {
    lines_check <- raw$check$chunk_lines
    if (!length(lines_check)) {
      lines_check <- list(seq_along(raw$check$src))
    }
    script_coverage_check(raw$check$src, raw$check$nodes, lines_check)
  }
  script_shape_check(
    raw$src %||% character(),
    raw$nodes,
    tokens = is.null(uncovered) || is.null(uncovered$not_checked)
  )
  translation_lay_out(tr)
}

#' Run a SAS program on the R engine
#'
#' The macro processor hands complete steps to the executor one at a time
#' (at RUN; / QUIT; / step boundaries), so CALL SYMPUT(X) results are visible to
#' the macro code that follows the step, including inside macro bodies.
#'
#' @inheritParams sas_translate
#' @param code SAS source code. Give either `code` or `file`.
#' @param file The path of a SAS program file (`.sas`), read as UTF-8 text,
#'   instead of `code`.
#' @param on_error What an ERROR of the program does (a syntax error, an unknown function,
#'   a missing input data set, an ERROR in PROC SQL ...). `"sas"` (the
#'   default; option `sasonr.on_error`) uses the batch-mode error handling: the
#'   failing step is not run, syntax-check mode (OBS=0) applies to the rest of
#'   the program (later steps are compiled but not run; global statements and
#'   the macro language still are), `SYSERR`/`SYSCC` are set and the result has
#'   `status = "error"`, the ERROR lines in `$log` and WORK as the failing step
#'   leaves it.
#'   `"abort"` stops with the classed R condition instead. Features sasonr does
#'   not support (`sasonr_unsupported`) always stop the run: they are not errors of
#'   the program.
#' @param session A session from [sas_session()]: the program runs as one more
#'   submission to it (WORK, macro variables, user formats, options and titles
#'   of earlier submissions are visible; `work` data sets are added to its
#'   WORK). `NULL` (the default) runs in a fresh session that is discarded
#'   afterwards.
#' @return A `sasonr_result`: `$log` (the log: the program lines with the
#'   NOTEs, WARNINGs, ERRORs and PUT output; see [sas_log()]), `$log_events`
#'   (a tibble of the log events), `$listing` (procedure output: the lines of
#'   the listing file, each page headed by the page break of the FORMDLIM=
#'   option, a line of that character between two lines with one blank, or
#'   a form feed at the start of its first line under `FORMDLIM=''`), `$ods` (a
#'   `sas_ods` object whose `@tables` hold the ODS tables of the procedure output
#'   in output order; in strict mode the PROC FREQ statistic tables whose
#'   full-precision values are not supported yet are left out, their names in
#'   `$ods_left_out` (a character vector, empty when none are left out)),
#'   `$ods_left_out` (the left-out table names as a character vector), `$work` (output data sets with trailing blanks removed and column names in display case, as [sas_work()] gives them),
#'   `$translation` (the R code of each step, as [sas_translate()] gives it;
#'   it is laid out the first time `$translation` is read), `$macro_vars` (global macro variables), `$status`
#'   (`"ok"` or `"error"`), `$errors` (the ERROR messages) and `$error_line`
#'   (SAS line of the first ERROR). With a `session`, `$log`, `$log_events`, `$listing`,
#'   `$translation`, `$status` and `$errors` describe this submission, `$work`
#'   and `$macro_vars` the whole session. Printing the result shows the log,
#'   the listing and the WORK data sets, and the HTML document in the viewer
#'   when R runs interactively with one; `options(sasonr.print = )` chooses
#'   the parts ([sasonr_print]). The result keeps its laid-out translation in an
#'   environment, so `identical()` of two results is `FALSE`: compare their
#'   `$work` and `$log` instead.
#' @section Timing:
#' With `options(sasonr.timing = TRUE)` the result also has `$timing`, a
#' tibble with one row per step (a DATA step, a PROC step, or one statement
#' of PROC SQL) and a last row `"(end of run)"`. Its columns:
#'
#' | Column | Content |
#' |---|---|
#' | `step` | row number |
#' | `line` | SAS line where the step starts |
#' | `kind` | `"DATA"`, `"PROC SORT"`, `"PROC SQL CREATE_TABLE"` ... |
#' | `level` | `"L1"`, `"L2"` or `"L3"` for a DATA step, `"PROC"`, `"SQL"` |
#' | `translate` | macro processing, parsing and translating the step, and the global statements before it |
#' | `read` | reading the members of permanent libraries (`LIBNAME`) the step reads |
#' | `execute` | running the step (for PROC SQL: building and running its query) |
#' | `write` | writing the members of permanent libraries the step wrote |
#' | `log` | the log messages, the listing and the other end-of-step work |
#' | `total` | the sum of the five times |
#'
#' Times are elapsed seconds. The rows add up to the time of the whole
#' run. A member that a step reads again is read from memory, so its
#' `read` time is about zero. When the option is off (the default) sasonr
#' measures nothing and the result has no `$timing`.
#' @examples
#' res <- sas_run(
#'   "
#' data class;
#'   input name $ age;
#'   length group $ 5;
#'   if age >= 13 then group = 'teen'; else group = 'child';
#'   datalines;
#' Alice 12
#' Bob 14
#' ;
#' run;
#' proc print data=class; run;
#' "
#' )
#' res$work$class
#' cat(sas_ods_listing(res), sep = "\n")
#'
#' # a program file
#' f <- tempfile(fileext = ".sas")
#' writeLines("data a; x = 1; run;", f)
#' sas_run(file = f)$work$a
#'
#' # the time of each step
#' old <- options(sasonr.timing = TRUE)
#' res <- sas_run(
#'   "data a; do i = 1 to 3; output; end; run;
#' proc sort data=a; by descending i; run;"
#' )
#' res$timing
#' options(old)
#' @export
sas_run <- function(
  code,
  file = NULL,
  work = list(),
  level = c("auto", "L3"),
  on_error = getOption("sasonr.on_error", c("sas", "abort")),
  session = NULL
) {
  code <- run_code_or_file(code, file, missing(code))
  # options(sasonr.timing = TRUE): the time of each step (timing.R)
  timing <- timing_new()
  level <- rlang::arg_match(level)
  on_error <- rlang::arg_match(on_error, c("sas", "abort"))
  if (is.null(session)) {
    # a throw-away session, closed (SQL connection) when the run ends
    session <- SasSession$new()
    on.exit(session$close(reuse = TRUE), add = TRUE)
  } else {
    check_session(session)
  }
  # a nested submission to the same session fails here, before anything changes
  session_enter(session)
  on.exit(session_leave(session), add = TRUE)
  # a run is a program of its own: it starts outside syntax-check mode (its
  # engine does), and the step verbs after it start there too
  session$check_mode <- NULL
  session_add_work(session, work)
  macro_session_local_options(session)
  eng <- new_engine(session, level, execute = TRUE)
  eng$on_error <- on_error
  # macro-time ERRORs (mac_eval_catch()): written and continued in "sas" mode,
  # raised in "abort" mode; restored when the submission ends (a later
  # translation, check or step of the same session must not inherit it)
  old_rt_mode <- session$rt$on_error_mode
  session$rt$on_error_mode <- on_error
  on.exit(session$rt$on_error_mode <- old_rt_mode, add = TRUE)
  eng$status <- "ok"
  eng$inputs <- tolower(names(work))
  eng$timing <- timing
  # bind the session for the generated code and the run-time helpers (the
  # restore is registered first: an interrupt in between leaves nothing bound)
  old <- .active$session
  on.exit(sas_rt_active(old), add = TRUE)
  sas_rt_active(session)
  # the approximate-features NOTE also ends a submission that an R error
  # stops (before its events go to the session)
  on.exit(log_approx_close(eng), add = TRUE)
  on.exit(engine_flush(eng), add = TRUE)
  if (on_error == "sas") {
    # step ERRORs are handled by engine_exec(); a condition that reaches this
    # level was raised by the macro processor, whose error handling
    # (ERROR text, stopping the macro, what %LET receives) is not implemented
    tryCatch(
      engine_program(eng, code),
      sasonr_syntax_error = function(e) macro_error_unsupported(e),
      sasonr_runtime_error = function(e) macro_error_unsupported(e)
    )
  } else {
    engine_program(eng, code)
  }
  log_approx_close(eng)
  res <- engine_result(eng)
  if (!is.null(timing)) {
    res[["timing"]] <- timing_table(timing)
  }
  res
}

# The program of sas_run(): `code`, or the text of `file` (UTF-8).
run_code_or_file <- function(code, file, no_code) {
  if (is.null(file)) {
    if (no_code) {
      rlang::abort("Give the program as `code` or `file`.", class = "sasonr_error")
    }
    return(code)
  }
  if (!no_code) {
    rlang::abort("Give `code` or `file`, not both.", class = "sasonr_error")
  }
  if (!rlang::is_string(file) || !file.exists(file) || dir.exists(file)) {
    rlang::abort("`file` must be the path of an existing SAS program file.", class = "sasonr_error")
  }
  paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

macro_error_unsupported <- function(e) {
  msg <- sub("^(Syntax error|Runtime error): ", "", conditionMessage(e))
  signal_error(
    paste0("Unsupported: macro-time error handling (", msg, ")"),
    class = c("sasonr_unsupported", "sasonr_error"),
    sas_line = e$sas_line
  )
}

# sas_run(code, on_error = "abort") that keeps what ran before an error:
# list(result, error).  `result` is the sasonr_result of the steps run before
# the error (NULL when it cannot be built), `error` the condition (NULL on
# success).  Not called inside the package: it is kept for callers that use
# it as sasonr:::engine_run_partial().
engine_run_partial <- function(code) {
  session <- SasSession$new()
  on.exit(session$close(), add = TRUE)
  macro_session_local_options(session)
  eng <- new_engine(session, "auto", execute = TRUE)
  eng$on_error <- "abort"
  eng$status <- "ok"
  old <- .active$session
  on.exit(sas_rt_active(old), add = TRUE)
  sas_rt_active(session)
  err <- tryCatch(
    {
      engine_program(eng, code)
      NULL
    },
    error = function(e) e
  )
  res <- if (is.null(err)) {
    engine_result(eng)
  } else {
    tryCatch(engine_result(eng), error = function(e) NULL)
  }
  list(result = res, error = err)
}

# Append procedure output to the listing of the submission: each step starts
# a new page, and a page-break element (lst_page_break) in `lst` starts
# another one (listing_pages.R).  sasonr writes the listing pages under
# NODATE NONUMBER PAGESIZE=MAX with FORMDLIM=' ', FORMDLIM='' or another
# one-character FORMDLIM=.  Other values add a header line with the date or
# page number (DATE, NUMBER), or break a long output into pages with
# repeated headings (PAGESIZE=): output written under them fails loud.  An
# output of at most PAGESIZE - 3 lines fits on one page (margin for the
# title lines).  Under CENTER the lines are centred (listing_center.R).
# `proc` NULL: the FILE PRINT pages of a DATA step (sas_rt_print_file()
# already sized them to PAGESIZE).
engine_add_listing <- function(eng, lst, line = NULL, warn = TRUE, proc = NULL) {
  if (length(lst) == 0) {
    return(invisible())
  }
  o <- eng$session$options
  # MISSING=: the output of the procedures whose missing values go through
  # the format engine (miss_text()); PROC MEANS and FREQ write some missing
  # statistics as '.' themselves: their output is accepted when it has no
  # '.' standing alone
  if (!identical(o$missing %||% ".", ".") && !is.null(proc) && !proc %in% missing_opt_procs) {
    if (
      !proc %in% c("means", "summary", "freq") ||
        any(grepl("(^|\\s)\\.(\\s|$)", as.character(lst)))
    ) {
      abort_unsupported(
        paste0("the output of PROC ", toupper(proc), " under OPTIONS MISSING="),
        line
      )
    }
  }
  # a closed LISTING destination: no pages; with no destination open at all
  # the WARNING (the step layer writes it before the step's NOTEs)
  if (!isTRUE(eng$ods_dest@listing_open)) {
    if (warn && ods_no_destination(eng$session)) {
      # (where PROC DATASETS writes it among its NOTEs is not implemented)
      if (identical(proc, "datasets")) {
        abort_unsupported("PROC DATASETS output with no ODS destination open", line)
      }
      log_emit(eng, id = "ods.no_destination")
    }
    return(invisible())
  }
  first <- length(eng$session$listing) + length(eng$listing) == 0L
  pages <- if (isTRUE(o$center) && !lst_marked(lst)) {
    character()
  } else {
    lst_paginate(lst, o, first, line)
  }
  # #BYVAL, #BYVAR and #BYLINE are replaced only in PROC TABULATE titles
  if (any(grepl("#by(val|var|line)", pages, ignore.case = TRUE))) {
    abort_unsupported("#BYVAL, #BYVAR or #BYLINE in a TITLE or FOOTNOTE of this output", line)
  }
  # the lines of the longest page (TITLE lines included)
  longest <- max(c(0L, tabulate(cumsum(startsWith(pages, "\f")) + 1L)))
  # (the lines of the longest page without its page mark)
  page_lines <- max(c(
    0L,
    tabulate((cumsum(startsWith(pages, "\f")) + 1L)[!startsWith(pages, "\f")])
  ))
  foot <- eng$ods_settings@footnotes
  bad <- c(
    if (isTRUE(o$center) && !lst_marked(lst)) "CENTER",
    if (isTRUE(o$date)) "DATE",
    if (isTRUE(o$number)) "NUMBER",
    if (nchar(o$formdlim) > 1L) "FORMDLIM= of more than one character",
    # (PROC REPORT makes its own pages: a page holds PAGESIZE lines less the
    # FOOTNOTE lines and the blank line above them, report_pages())
    if (
      !is.null(proc) &&
        !(identical(proc, "report") && length(foot)) &&
        longest + 3L + length(foot) > o$pagesize
    ) {
      paste0("PAGESIZE=", o$pagesize, " (output longer than one page)")
    },
    if (identical(proc, "report") && length(foot) && page_lines + 1L + length(foot) > o$pagesize) {
      paste0("PAGESIZE=", o$pagesize, " (output longer than one page)")
    },
    if (is.null(proc) && length(foot)) "FOOTNOTE (FILE PRINT pages with FOOTNOTE lines)"
  )
  if (length(bad)) {
    abort_unsupported(
      paste0(
        if (is.null(proc)) {
          "FILE PRINT output under OPTIONS "
        } else {
          "procedure output under OPTIONS "
        },
        paste(bad, collapse = ", "),
        " (only the NODATE NONUMBER PAGESIZE=MAX listing is supported, under CENTER for the",
        " outputs whose centring is implemented)"
      ),
      line
    )
  }
  if (length(foot)) {
    pages <- lst_add_footnotes(pages, foot, o)
  }
  log_page_listing(eng)
  eng$listing <- c(eng$listing, pages)
  # the pages of the session listing: the numbers of the pages added (for
  # the NOTE "The PROCEDURE ... printed page N.")
  n_new <- sum(startsWith(pages, "\f")) +
    (length(pages) > 0L && first && !startsWith(pages[1L], "\f"))
  done <- eng$ods_dest@lst_page_count
  eng_set_ods_dest(eng, ods_dest_with_pages(eng$ods_dest, n_new))
  if (n_new) {
    log_printed_add(eng, proc %||% "data", done + 1L, done + n_new)
  }
  invisible()
}

# The procedures whose listing under OPTIONS MISSING= is implemented: their
# missing values are written by the format engine (miss_text()).  PROC REPORT
# orders an ORDER / GROUP item by that text too (ORDER=FORMATTED).
missing_opt_procs <- c("print", "sql", "contents", "report")

# FOOTNOTE lines at the bottom of each page: the page (the lines after its
# page mark) is filled with blank lines to PAGESIZE lines (MAX: 32767), the
# last lines being the FOOTNOTE lines (blank for an undefined line below the
# last one); under CENTER each line is centred on its own.
lst_add_footnotes <- function(pages, foot, o) {
  ps <- if (is.finite(o$pagesize)) as.integer(o$pagesize) else 32767L
  if (isTRUE(o$center)) {
    w <- nchar(foot)
    foot <- ifelse(nzchar(foot), paste0(strrep(" ", (o$linesize - w) %/% 2L), foot), foot)
  }
  # a page mark (lst_page_mark(): the FORMDLIM= line or the form feed of
  # FORMDLIM='') is not a line of the page
  mark <- startsWith(pages, "\f")
  # the pages split once (not a search of all lines per page)
  by_page <- split(seq_along(pages), cumsum(mark))
  out <- vector("list", length(by_page))
  for (k in seq_along(by_page)) {
    i <- by_page[[k]]
    pg <- pages[i]
    head <- if (mark[i[1]]) pg[1] else character()
    body <- if (length(head)) pg[-1] else pg
    pad <- ps - length(body) - length(foot)
    out[[k]] <- c(head, body, rep("", max(pad, 0L)), foot)
  }
  unlist(out)
}

# The log and listing of a submission are appended to the session's cumulative
# log and listing when the submission ends (also after an R error).
engine_flush <- function(eng) {
  if (isTRUE(eng$flushed)) {
    return(invisible())
  }
  eng$flushed <- TRUE
  s <- eng$session
  log_page_flush(eng)
  log_flush(eng)
  # appended in place (c() copied the whole listing per submission)
  env_append_vec(s, "listing", as.character(eng$listing))
  s$ods_settings <- eng$ods_settings
  s$ods_dest <- eng$ods_dest
  # the subscribers of the session events (the results page, ide_hooks.R)
  session_emit("program_finished", s)
  invisible()
}

# Automatic macro variables (not listed among the user's global macro variables).
macro_auto_vars <- mac_auto_implemented

# The display-case names of a WORK member's columns (its metadata `disp`).
work_disp_names <- function(vars, m, member) {
  if (is.null(m)) {
    rlang::abort(
      paste0("WORK.", toupper(member), " has no metadata"),
      class = "sasonr_internal_error"
    )
  }
  # looked up by position once (`m@disp[k]` per variable was a scan)
  disp <- if (length(vars)) m@disp[match(vars, m@names)] else character()
  vapply(
    seq_along(vars),
    function(i) {
      v <- vars[[i]]
      d <- disp[[i]]
      if (is.na(d) || is.null(d) || !identical(tolower(d), v)) {
        rlang::abort(
          paste0("variable ", v, " of WORK.", toupper(member), " has no display name"),
          class = "sasonr_internal_error"
        )
      }
      d
    },
    "",
    USE.NAMES = FALSE
  )
}

# The sasonr_result of an engine.
engine_result <- function(eng) {
  members <- mget(work_members(eng$session), envir = eng$session$work)
  out <- lapply(names(members), function(nm) work_out_member(eng$session, nm, members[[nm]]))
  names(out) <- names(members)
  # (the kept values of members replaced or deleted since are released)
  for (nm in ls(eng$session$work_out)) {
    if (
      !identical(
        rlang::obj_address(eng$session$work_out[[nm]]$df),
        rlang::obj_address(members[[nm]])
      )
    ) {
      rm(list = nm, envir = eng$session$work_out)
    }
  }
  # (the result forms of members replaced or deleted since are released)
  for (nm in ls(eng$session$work_res)) {
    if (
      !identical(
        rlang::obj_address(eng$session$work_res[[nm]]$df),
        rlang::obj_address(members[[nm]])
      )
    ) {
      rm(list = nm, envir = eng$session$work_res)
    }
  }
  # column names in display case, as sas_work() gives them
  for (nm in names(out)) {
    names(out[[nm]]) <- work_disp_names(names(out[[nm]]), eng$session$meta[[nm]], nm)
  }
  mv <- as.list(eng$mses$globals)
  autos <- macro_auto_vars
  mv <- mv[setdiff(sort(names(mv)), autos)]
  dsn <- sort(names(out) %||% character())
  ods_tables <- freq_ods_strict(eng$ods)
  ods_left <- attr(ods_tables, "sasonr_left_out", exact = TRUE) %||% character()
  attributes(ods_tables) <- NULL
  structure(
    list(
      log = log_view_plain(ev <- log_result_events(eng), log_echo_default),
      log_events = ev,
      listing = lst_text(eng$listing),
      ods = sas_ods(ods_tables),
      ods_left_out = ods_left,
      work = out[dsn],
      meta = eng$session$meta[intersect(dsn, names(eng$session$meta))],
      unordered = intersect(eng$session$unordered, dsn),
      translation = structure(
        list(
          steps = eng$steps,
          script = script_raw(
            eng$script,
            "trace",
            eng$inputs %||% character(),
            eng$program$lines,
            eng$chunk_lines,
            script_macro_defs_snapshot(eng$mses)
          )
        ),
        class = "sasonr_translation"
      ),
      macro_vars = mv,
      status = eng$status,
      errors = eng$errors %||% character(),
      error_line = eng$error_line %||% NA_integer_
    ),
    # the procedure outputs of the HTML destination (sas_ods_html())
    html_output = eng_html_values(eng),
    # the listing with its page marks (printed by lst_console())
    listing_pages = eng$listing,
    # the user formats of the session (sas_view() of the result)
    formats = if (length(fmts <- as.list(eng$session$formats))) fmts,
    # the laid-out translation, made when `$translation` is first read
    # (result_translation())
    translation_cache = new.env(parent = emptyenv()),
    class = "sasonr_result"
  )
}

#' @export
print.sasonr_translation <- function(x, ...) {
  for (s in x$steps) {
    cat(s$code, "\n\n", sep = "")
  }
  invisible(x)
}

# A program marked LATIN1 whose code (outside comments) holds a byte 0x80-0x9F
# and changes case or tests character classes: whether such a byte is a
# control character (LATIN1) or a letter (WLATIN1, the Windows code page) is
# not known from the text, so the result is not known either.  Text in another
# code page is to be passed in UTF-8.
src_latin1_check <- function(code) {
  if (!any(Encoding(code) == "latin1")) {
    return(invisible())
  }
  text <- paste(src_utf8(code), collapse = "\n")
  if (!grepl("[\u0080-\u009f]", text, perl = TRUE)) {
    return(invisible())
  }
  tok <- sas_tokens(text)
  # comments and the text of TITLE and FOOTNOTE statements do not count
  keep <- tok$kind != "comment"
  semi <- tok$kind == "semi"
  stmt <- cumsum(c(TRUE, semi[-length(semi)]))
  sig <- which(!tok$kind %in% c("ws", "newline", "comment"))
  first <- tapply(sig, stmt[sig], min)
  head_word <- tolower(tok$text[first])
  titled <- names(first)[grepl("^(title|footnote)[0-9]*$", head_word)]
  keep[as.character(stmt) %in% titled] <- FALSE
  live <- paste(tok$text[keep], collapse = "")
  fns <- paste0(
    # case mapping (UPCASE, %QUPCASE, $UPCASE., INVALUE (UPCASE) ...) anywhere;
    # character classes and the I modifier of the search functions
    "\\b[kq]?(upcase|lowcase|propcase)\\b|",
    "\\b(upper|lower|any(alnum|alpha|cntrl|graph|lower|print|punct|space|upper|first|name)|",
    "not(alnum|alpha|cntrl|graph|lower|print|punct|space|upper|first|name)|k?compress|prx[a-z]+|",
    "k?index[cw]?|find[cw]?|count[cw]?|k?compare|k?scan|k?verify)\\s*\\("
  )
  if (
    grepl("[\u0080-\u009f]", live, perl = TRUE) && grepl(fns, live, ignore.case = TRUE, perl = TRUE)
  ) {
    abort_unsupported(paste0(
      "a program in LATIN1 with bytes 0x80-0x9F in its code and case mapping or ",
      "character classes (pass text of another code page in UTF-8)"
    ))
  }
  invisible()
}
