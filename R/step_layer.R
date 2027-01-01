# The step layer (spec 12 sections 2 and 4): what every executed DATA or
# PROC step does after its code ran, in one place.  A step is
#
#   snapshot      the reading of the input in the step's code (`.df <- ...`
#                 applies the data set options and WHERE and records the
#                 observations read for the read NOTE, sas_rt_note_read());
#   computation   the DATA step body, or the procedure (sas_rt_proc(); for a
#                 procedure with its procedure form the same computation in
#                 both paths, a program step and sas_proc_step());
#   merge         a procedure result into the session (proc_step_merge(),
#                 proc_merge_session());
#   close         step_finish(): the output data sets in syntax-check mode
#                 and of a stopped step, the end-of-step log (compile NOTEs,
#                 what the step wrote, the read NOTEs, the procedure's NOTEs,
#                 the data set NOTEs), the listing, the ODS destinations,
#                 SYSERR and the run-time metadata.
#
# The program path (sas_run()) and the step verbs (sas_proc_step(),
# sas_data_step(): script_submit() with the step given) both run their steps
# in engine_exec_steps(), which calls step_finish() after the step's code.
# A procedure that gets its procedure form only registers it (proc_registry.R
# `form`): its translation (translate_proc_form()) reads the input and calls
# sas_rt_proc() with `merge = TRUE`, and the step layer merges its result.
# Syntax-check mode before a step (whether a step runs at all) stays in
# engine_check_step().

# The end of an executed step `step` (its translation `tr`, the environment
# `env` its code ran in).  `sc_empty`: the data sets the step read with 0
# observations (PROC TRANSPOSE in syntax-check mode, engine_check_step()).
step_finish <- function(eng, step, tr, env, sc_empty = character()) {
  if (isTRUE(tr$merge)) {
    proc_step_merge(eng, step, env)
  }
  stopped <- step_finish_outputs(eng, step, tr, env, sc_empty)
  # members written through the XPORT engine: their NOTEs before the log of
  # the data sets (library_xport.R)
  lib_xport_step_notes(eng, step, tr, env, stopped)
  step_finish_log(eng, step, tr, env, stopped)
  step_finish_kept(eng)
  html_out <- step_finish_destinations(eng, step, tr, env)
  step_finish_status(eng, env, stopped, null = isTRUE(step$null))
  # the subscribers of the session events (the results page, ide_hooks.R)
  session_emit("step_finished", eng$session, html_out)
  invisible()
}

# The output data sets that existed before a stopped step (their WARNING
# that they were not replaced follows their "may be incomplete" WARNING,
# log_emit_datasets()): their data and metadata as before the step.
step_finish_kept <- function(eng) {
  step_restore_outputs(eng, eng$stop_kept %||% character())
  eng$stop_kept <- NULL
  invisible()
}

# Output data sets `outputs` as they were before the step: a member of a
# permanent library as the session last read or wrote it (or not in the
# session), a WORK member as before (or removed when it is new).
step_restore_outputs <- function(eng, outputs) {
  for (nm in outputs) {
    if (grepl(".", nm, fixed = TRUE)) {
      meta_restore_kept(eng, nm)
    } else if (!is.null(eng$data_before[[nm]])) {
      assign(nm, eng$data_before[[nm]], envir = eng$session$work)
      eng$session$meta[[nm]] <- eng$meta_before[[nm]]
    } else if (nm %in% names(eng$data_before)) {
      if (exists(nm, envir = eng$session$work, inherits = FALSE)) {
        rm(list = nm, envir = eng$session$work)
      }
      eng$session$meta[[nm]] <- NULL
    }
  }
  invisible()
}

# A procedure with its procedure form: the result `.r` of the step's code
# merged into the session (proc_merge_session(): its messages, macro
# variables and output data sets); its listing, tables and the metadata of
# its output data sets go to what the step writes (`env`).
proc_step_merge <- function(eng, step, env) {
  env$.r <- proc_result_stamp_context(env$.r, eng$ods_settings, eng$step_no %||% 0L)
  m <- proc_merge_session(eng$session, env$.r, step)
  env$.lst <- sas_rt_lst_c(env$.lst, m$listing)
  env$.ods <- c(env$.ods, m$tables)
  new <- m$meta
  if (length(new)) {
    n0 <- length(env$.meta)
    env$.meta[n0 + seq_along(new)] <- new
    names(env$.meta) <- c(names(env$.meta)[seq_len(n0)], names(new))
  }
  invisible(m)
}

# The output data sets of the step in syntax-check mode and of a stopped
# DATA step, and the storage of short numbers.  Returns whether the step was
# stopped.
step_finish_outputs <- function(eng, step, tr, env, sc_empty) {
  rt <- eng$session$rt
  # PROC TRANSPOSE in syntax-check mode (engine_check_step(), `sc_empty`) ran
  # on its input with 0 observations; the merge of its result
  # (proc_step_merge()) wrote its OUT= data set to WORK
  if (!length(sc_empty) && isTRUE(eng$syntax_check)) {
    # PROC CONTENTS in syntax-check mode (engine_check_step()): OUT= has 0
    # observations
    for (nm in tr$outputs) {
      assign(nm, get(nm, envir = eng$session$work)[0, , drop = FALSE], envir = eng$session$work)
    }
  }
  stopped <- step$type == "data" && isTRUE(rt$stop_step)
  # an output data set that existed before the step is not replaced by a
  # stopped step ("was not replaced because this step was stopped", after the
  # "may be incomplete" WARNING; step_finish_kept())
  eng$stop_kept <- character()
  if (stopped) {
    for (nm in tr$outputs) {
      existed <- if (grepl(".", nm, fixed = TRUE)) {
        stopped_output_exists(eng, nm)
      } else {
        !is.null(eng$data_before[[nm]])
      }
      if (existed) eng$stop_kept <- c(eng$stop_kept, nm)
    }
  }
  if (stopped) {
    # An execution-time ERROR that stops the step (SYMGET): the step ends
    # after the current observation and keeps what was written ("WARNING: The
    # data set ... may be incomplete").  Only a one-observation step is
    # supported; a longer step would have to stop part-way through.
    big <- vapply(
      tr$outputs,
      function(nm) NROW(get0(nm, envir = eng$session$work, inherits = FALSE)) > 1L,
      logical(1)
    )
    if (any(big) && !isTRUE(rt$allow_partial_stop)) {
      step_restore_outputs(eng, tr$outputs)
      abort_unsupported(
        "an execution-time ERROR that stops a DATA step with more than one observation",
        step$line
      )
    }
    if (isTRUE(step$null_mixed)) {
      # what a stopped `data a _null_;` step does is not implemented
      step_restore_outputs(eng, tr$outputs)
      abort_unsupported(
        "an execution-time ERROR that stops a DATA step with _NULL_ among other output data sets",
        step$line
      )
    }
    if (!identical(eng$on_error, "sas")) {
      step_restore_outputs(eng, tr$outputs)
      abort_runtime("an execution-time ERROR stopped the DATA step", step$line)
    }
    eng$status <- "error"
    env_append_vec(eng, "errors", "An execution-time ERROR stopped the DATA step.")
    if (is.null(eng$error_line)) {
      eng$error_line <- step$line
    }
    notes <- isTRUE(eng$session$options$notes)
    if (notes) {
      log_buffer_add(env, log_render("step.stopped"))
    }
    # a DATA step that creates a data set and is stopped by an ERROR starts
    # syntax-check mode (OBS=0) under SYNTAXCHECK, the batch default; DATA
    # _NULL_ does not.  The NOTE comes right after the "stopped" NOTE (both
    # NOTEs are left out under NONOTES).
    if (
      !isTRUE(step$null) && !isTRUE(eng$syntax_check) && !isTRUE(eng$session$options$nosyntaxcheck)
    ) {
      if (notes) {
        log_buffer_add(env, log_render("step.syntax_check"))
      }
      eng$syntax_check <- TRUE
    }
  }
  if (step$type == "data") {
    engine_store_numlen(eng, tr$outputs)
  }
  stopped
}

# The log of the end of the step (log_step_close()) and its listing.
step_finish_log <- function(eng, step, tr, env, stopped) {
  rt <- eng$session$rt
  # ODS TRACE ON: the "Output Added" lines of the step's tables
  if (isTRUE(eng$ods_settings@ods_trace) && length(env$.ods)) {
    rt$trace_lines <- ods_trace_lines(env$.ods, step)
  }
  # PROC PRINT with an ODS OUTPUT request pending: the table is not created
  if (step$type == "proc" && step$name == "print" && length(eng$ods_settings@ods_output) > 0) {
    rt$ods_missing <- eng$ods_settings@ods_output[[1]]$object
  }
  # procedure output with no ODS destination open: the WARNING comes before
  # the step's NOTEs; a DATA step writing to the closed listing fails loud
  if (
    length(env$.lst) &&
      step$type == "proc" &&
      identical(eng$session$options$byline, FALSE) &&
      any(vapply(step$stmts %||% list(), function(s) identical(s$stmt, "by"), NA))
  ) {
    abort_unsupported("BY-group procedure output under OPTIONS NOBYLINE", step$line)
  }
  # FILE PRINT: its pages in an ODS HTML FILE= or RTF file, and the lines of
  # a step that stopped, are not modelled (the results HTML leaves them out)
  if (step$type == "data" && !is.null(eng$session$rt$print_n)) {
    s <- eng$session
    if (!is.null(s$ods_html_file) || !is.null(s$ods_rtf)) {
      abort_unsupported(
        "FILE PRINT output with an ODS HTML FILE= or RTF destination open",
        step$line
      )
    }
    if (isTRUE(stopped)) {
      abort_unsupported("FILE PRINT output of a DATA step that stopped", step$line)
    }
  }
  if (length(env$.lst) && !isTRUE(eng$session$ods_listing)) {
    if (step$type != "proc") {
      abort_unsupported("FILE PRINT output with the LISTING destination closed", step$line)
    }
    if (ods_no_destination(eng$session)) {
      log_emit(eng, id = "ods.no_destination")
    }
  }
  log_step_close(
    eng,
    if (step$type == "data") "data" else "proc",
    tr = tr,
    env = env,
    stopped = stopped,
    notes = isTRUE(eng$session$options$notes) && eng$step_notes
  )
  engine_add_listing(
    eng,
    env$.lst,
    step$line,
    warn = FALSE,
    proc = if (step$type == "proc") step$name
  )
  # the NOTE on the pages the step printed, after its other NOTEs
  log_printed_note(eng)
  invisible()
}

# The RTF render table of one ODS table: the procedure-specific layout is
# built before the document writer is called; the writer draws the model.
step_rtf_table <- function(tb) {
  tpl <- ods_table_get(tb, "template")
  m <- if (identical(tpl, "base.report")) {
    layout_report(tb, "rtf")
  } else if (identical(tpl, "base.tabulate")) {
    layout_tabulate(tb, "rtf")
  } else if (identical(tpl, "base.print")) {
    layout_print(tb, "rtf")
  } else {
    NULL
  }
  list(
    template = tpl,
    by = ods_table_get(tb, "by"),
    table = ods_table_get(tb, "table"),
    render = m
  )
}

# _LAST_ after ODS OUTPUT data sets, the end of the ODS OUTPUT requests, and
# the step's tables in the ODS destinations (HTML, RTF).  The value: the
# procedure output the HTML destination received (a list of 0 or 1).
step_finish_destinations <- function(eng, step, tr, env) {
  html_out <- list()
  rt <- eng$session$rt
  # the ODS OUTPUT requests end with the PROC step (no PERSIST=).  A step
  # that wrote one ODS OUTPUT data set and no other data set makes it _LAST_.
  if (length(rt$ods_notes) == 1L && length(tr$outputs) == 0L) {
    session_set_last(eng$session, tolower(rt$ods_notes[[1]]$name))
  } else if (length(rt$ods_notes) > 0L && length(tr$outputs) == 0L) {
    eng$session$last_ods <- TRUE
  }
  # ODS PROCLABEL lasts for one procedure step
  proclabel <- NULL
  if (step$type == "proc") {
    proclabel <- eng$ods_settings@proclabel
    eng_set_ods_settings(eng, ods_output = list(), proclabel = NULL)
  }
  ods_escapechar_check(eng, step, env)
  eng$ods <- c(eng$ods, env$.ods)
  # every table goes to the HTML destination; sas_ods_html() stops on the ones
  # it cannot draw (PROC PRINT, PROC FREQ) instead of leaving them out
  html_tables <- env$.ods
  # PROC FREQ output that is not an ODS table yet (n-way and LIST tables):
  # a marker without an HTML view
  if (isTRUE(rt$freq_lines)) {
    html_tables <- c(
      html_tables,
      list(sas_ods_table(
        tibble::tibble(),
        name = "Freq",
        label = "Freq",
        path = "Freq.Freq",
        context = sas_ods_context(proc = "Freq"),
        kind = "base.freq.lines"
      ))
    )
  }
  if (length(html_tables) > 0 && isTRUE(eng$session$ods_html)) {
    o <- list(
      proc = step$name,
      line = step$line,
      titles = env$.titles,
      footnotes = eng$ods_settings@footnotes,
      tables = html_tables,
      center = html_center(eng$session$options),
      styled = any(eng$ods_settings@titles_styled) || any(eng$ods_settings@footnotes_styled)
    )
    o$proclabel <- proclabel
    eng$html <- c(eng$html, list(o))
    html_out <- list(o)
    if (!is.null(eng$session$ods_html_file)) {
      tpl <- vapply(html_tables, function(tb) ods_table_get(tb, "template") %||% "", "")
      if (any(tpl %in% html_undrawn)) {
        abort_unsupported(paste0("the HTML output of PROC ", toupper(step$name)), step$line)
      }
      eng$session$ods_html_file$outputs <- c(eng$session$ods_html_file$outputs, list(o))
    }
  }
  if (length(env$.ods) > 0 && !is.null(eng$session$ods_rtf)) {
    so <- eng$session$options
    if (isTRUE(so$landscape) || isTRUE(so$margins_set)) {
      abort_unsupported(
        "ODS RTF output under OPTIONS ORIENTATION= or the margin options",
        step$line
      )
    }
    tseg <- env$.title_segs
    fseg <- eng$ods_settings@footnote_segs
    if (any(vapply(c(tseg, fseg), function(x) isTRUE(x$other), logical(1)))) {
      abort_unsupported(
        "TITLE or FOOTNOTE options other than J=, BOLD and ITALIC in ODS RTF output",
        step$line
      )
    }
    eng$session$ods_rtf$outputs <- c(
      eng$session$ods_rtf$outputs,
      list(list(
        proc = step$name,
        line = step$line,
        titles = env$.titles,
        footnotes = eng$ods_settings@footnotes,
        title_segs = tseg,
        footnote_segs = fseg,
        nocenter = isTRUE(so$center_set) && !isTRUE(so$center),
        center = isTRUE(so$center_set) && isTRUE(so$center),
        escapechar = ods_escapechar_or_null(eng$ods_settings),
        tables = lapply(env$.ods, step_rtf_table)
      ))
    )
  }
  invisible(html_out)
}

# SYSERR after a step that ran (3 in syntax-check mode, else 0; SYSERR and
# SYSCC 1012 after a DATA step stopped by an execution-time ERROR), and the
# metadata of output data sets whose layout is only known at run time (PROC
# TRANSPOSE, a merged procedure result).
step_finish_status <- function(eng, env, stopped = FALSE, null = FALSE) {
  if (stopped && (null || isTRUE(eng$session$options$nosyntaxcheck))) {
    # SYSERR and SYSCC after a stopped DATA _NULL_ step or a stopped step
    # under NOSYNTAXCHECK are not implemented: a reference fails loud
    mac_auto_unknown(
      eng$session$macro,
      c("syserr", "syscc"),
      "a DATA _NULL_ step, or a step under NOSYNTAXCHECK, stopped by an execution-time ERROR"
    )
  } else if (stopped) {
    err_set_macro(eng, syserr = 1012, syscc = 1012)
  } else if (identical(eng$on_error, "sas")) {
    err_set_macro(eng, syserr = if (isTRUE(eng$syntax_check)) 3 else 0)
  }
  if (length(env$.meta) > 0) {
    eng$session$meta[names(env$.meta)] <- env$.meta
  }
  invisible()
}

# Under ODS ESCAPECHAR, the inline formatting functions of titles, footnotes,
# labels and values are rendered only in the ODS RTF titles and footnotes
# (c{thispage}, c{lastpage}; rtf_title_runs()): the escape character in the
# text of the step's tables, or in the titles and footnotes of the LISTING
# destination or an ODS HTML file, fails loud.
ods_escapechar_check <- function(eng, step, env) {
  ch <- ods_escapechar_or_null(eng$ods_settings)
  if (is.null(ch) || (!length(env$.ods) && !length(env$.lst))) {
    return(invisible())
  }
  has <- function(x) any(grepl(ch, x, fixed = TRUE))
  for (tb in env$.ods) {
    df <- ods_table_data(tb)
    chr <- vapply(df, is.character, logical(1))
    labs <- vapply(df, function(v) attr(v, "label", exact = TRUE) %||% "", "")
    if (has(names(df)) || has(labs) || any(vapply(df[chr], has, logical(1)))) {
      abort_unsupported(
        "the ODS ESCAPECHAR character in the values or labels of procedure output",
        step$line
      )
    }
  }
  s <- eng$session
  if (
    (isTRUE(s$ods_listing) || !is.null(s$ods_html_file)) &&
      (has(env$.titles) || has(eng$ods_settings@footnotes))
  ) {
    abort_unsupported(
      "the ODS ESCAPECHAR character in TITLE or FOOTNOTE text of LISTING or HTML output",
      step$line
    )
  }
  invisible()
}

html_center <- function(o) if (isTRUE(o$center_set)) isTRUE(o$center) else TRUE
