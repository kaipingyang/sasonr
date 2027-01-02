# PROC COPY: copy data sets between WORK and permanent libraries (LIBNAME).
#
#   PROC COPY IN=libref OUT=libref <MEMTYPE=DATA>;
#     SELECT member ... ;  |  EXCLUDE member ... ;
#   RUN;
#
# A member keeps its values and attributes (data set label, sort information,
# type). The members are copied in the order of the SELECT statement, else in
# the order of their names; each writes "Copying IN.M to OUT.M
# (memtype=DATA).", the observations read and the data set created. From a
# transport (XPORT) library the step first notes that the library is
# sequential and each copy that BUFSIZE is not cloned. Not supported (fail
# loud): other options and statement options, member lists other than names,
# a member that is not found, a member read through Cross Environment Data
# Access (the copy keeps the foreign representation).

parse_proc_copy <- function(p, line) {
  advance(p)
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC COPY", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC COPY"), line)
    }
    o <- tk_low(p)
    oline <- tk_line(p)
    if (!is_op(p, "=", 1L) || tk_type(p, 2L) != "name") {
      abort_unsupported(paste0("PROC COPY option ", toupper(o)), oline)
    }
    v <- tk_low(p, 2L)
    advance(p, 3L)
    if (o %in% c("in", "out")) {
      opts[[o]] <- v
    } else if (o %in% c("memtype", "mt", "mtype")) {
      opts$memtype_data <- TRUE
      if (v != "data") {
        abort_unsupported(paste0("PROC COPY MEMTYPE=", toupper(v)), oline)
      }
    } else {
      abort_unsupported(paste0("PROC COPY option ", toupper(o), "="), oline)
    }
  }
  advance(p)
  if (is.null(opts$`in`) || is.null(opts$out)) {
    abort_unsupported("PROC COPY without IN= or OUT=", line)
  }
  body <- proc_parse_body(p, "copy", function(p, kw, sline) {
    if (!kw %in% c("select", "exclude")) {
      abort_unsupported(paste0("PROC COPY statement ", toupper(kw)), sline)
    }
    advance(p)
    names <- character()
    while (tk_type(p) == "name") {
      names <- c(names, tk_low(p))
      advance(p)
    }
    if (tk_type(p) != "semi" || !length(names)) {
      abort_unsupported(
        paste0("the ", toupper(kw), " statement of PROC COPY (only member names)"),
        sline
      )
    }
    advance(p)
    list(stmt = kw, names = names, line = sline)
  })
  kinds <- vapply(body$stmts, `[[`, "", "stmt")
  if (length(unique(kinds)) > 1L) {
    abort_unsupported("PROC COPY with both SELECT and EXCLUDE", line)
  }
  list(
    type = "proc",
    name = "copy",
    line = line,
    inlib = opts$`in`,
    outlib = opts$out,
    select = unlist(lapply(body$stmts[kinds == "select"], `[[`, "names")),
    exclude = unlist(lapply(body$stmts[kinds == "exclude"], `[[`, "names")),
    has_select = any(kinds == "select"),
    memtype_data = isTRUE(opts$memtype_data),
    titles = body$titles
  )
}

# The members of a library: WORK's, the .sas7bdat files of a V9 directory,
# the member of a transport file.
copy_lib_members <- function(session, ref, line) {
  if (ref == "work") {
    return(work_members(session))
  }
  lib <- session$libs[[ref]]
  if (is.null(lib)) {
    abort_unsupported(paste0("library ", toupper(ref), " (no LIBNAME assigns it)"), line)
  }
  if (identical(lib$engine, "XPORT")) {
    if (!file.exists(lib$path)) {
      abort_unsupported(paste0("PROC COPY from ", toupper(ref), " (its file does not exist)"), line)
    }
    m <- xpt_meta(lib$path)$members
    if (length(m) != 1L) {
      abort_unsupported(paste0("a transport file with several members (", toupper(ref), ")"), line)
    }
    return(tolower(m[[1]]$name))
  }
  f <- list.files(lib$path, pattern = "[.]sas7bdat$")
  sort(sub("[.]sas7bdat$", "", f[f == tolower(f)]))
}

engine_copy <- function(eng, step) {
  s <- eng$session
  line <- step$line
  inlib <- step$inlib
  outlib <- step$outlib
  if (inlib == outlib) {
    abort_unsupported("PROC COPY with the same IN= and OUT= library", line)
  }
  for (ref in c(inlib, outlib)) {
    if (ref %in% c("sashelp", "sasuser")) {
      abort_unsupported(paste0("PROC COPY with library ", toupper(ref)), line)
    }
  }
  if (outlib != "work") {
    lib <- s$libs[[outlib]]
    if (is.null(lib)) {
      abort_unsupported(paste0("library ", toupper(outlib), " (no LIBNAME assigns it)"), line)
    }
    lib_check_output(lib, paste0(outlib, "._all_"), line)
  }
  xport_out <- outlib != "work" && identical(s$libs[[outlib]]$engine, "XPORT")
  have <- copy_lib_members(s, inlib, line)
  # without MEMTYPE=DATA (the default is ALL) catalogs and views are copied
  # too, which is not modelled
  if (!isTRUE(step$memtype_data)) {
    other <- if (inlib == "work") {
      length(s$views) > 0L || length(ls(s$formats)) > 0L
    } else if (identical(s$libs[[inlib]]$engine, "V9")) {
      f <- list.files(s$libs[[inlib]]$path, pattern = "[.]sas7b")
      any(!grepl("[.]sas7b(dat|ndx)$", f))
    } else {
      FALSE
    }
    if (other) {
      abort_unsupported(
        paste0("PROC COPY of ", toupper(inlib), " without MEMTYPE=DATA (catalogs or views)"),
        line
      )
    }
  }
  mems <- if (isTRUE(step$has_select)) {
    miss <- setdiff(step$select, have)
    if (length(miss)) {
      abort_unsupported(
        paste0("PROC COPY SELECT of a member that is not found (", toupper(miss[1]), ")"),
        line
      )
    }
    unique(step$select)
  } else {
    setdiff(have, step$exclude)
  }
  key <- function(ref, m) if (ref == "work") m else paste0(ref, ".", m)
  xport <- inlib != "work" && identical(s$libs[[inlib]]$engine, "XPORT")
  notes <- if (xport) sprintf("NOTE: Input library %s is sequential.", toupper(inlib))
  for (m in mems) {
    kin <- key(inlib, m)
    kout <- key(outlib, m)
    if (inlib != "work") {
      got <- lib_load(s, kin, line)
      if (isTRUE(got$ceda)) {
        abort_unsupported(
          paste0("PROC COPY of ", toupper(kin), " (Cross Environment Data Access)"),
          line
        )
      }
    }
    d <- get(kin, envir = s$work)
    assign(kout, d, envir = s$work)
    s$meta[[kout]] <- s$meta[[kin]]
    s$unordered <- setdiff(s$unordered, kout)
    if (kin %in% s$unordered) {
      s$unordered <- c(s$unordered, kout)
    }
    notes <- c(
      notes,
      sprintf(
        "NOTE: Copying %s.%s to %s.%s (memtype=DATA).",
        toupper(inlib),
        toupper(m),
        toupper(outlib),
        toupper(m)
      ),
      if (xport) {
        "NOTE: BUFSIZE is not cloned when copying across different engines. System Option for BUFSIZE was used."
      },
      log_render("ds.read_lib", list(nobs = nrow(d), name = toupper(paste0(inlib, ".", m)))),
      dataset_note(kout, d)
    )
  }
  if (xport_out && length(mems)) {
    # the members PROC COPY wrote, in its order: the file holds them all
    # (lib_flush()); a member with values to truncate fails loud
    outs <- paste0(outlib, ".", mems)
    for (k in outs) {
      if (length(lib_xport_member(get(k, envir = s$work), s$meta[[k]], k)$notes)) {
        abort_unsupported(
          paste0("PROC COPY of ", toupper(k), " with values or labels to truncate"),
          line
        )
      }
    }
    eng$xport_ready <- outs
    eng$xport_copy <- TRUE
  }
  lib_flush(eng)
  # which data set PROC COPY leaves as _LAST_ is not modelled
  if (length(mems)) {
    s$last_ods <- TRUE
    mac_auto_unknown(eng$mses, c("syslast", "sysdsn"), paste0("PROC COPY (SAS line ", line, ")"))
  }
  if (rt_notes_on() && eng$step_notes) {
    log_emit_lines(eng, notes)
  }
  invisible()
}

# ---- the R verb ---------------------------------------------------------------

#' PROC COPY from R arguments
#'
#' `sas_proc_copy()` is the procedure form of PROC COPY: it returns the plan
#' that [sas_proc_step()] applies to a session. `inlib` and `outlib` are
#' library references (or `"work"`); `select` and `exclude` are member names.
#' `sas_copy_options()` builds the supported options (`memtype = "data"`).
#'
#' @param inlib,outlib The input and output library references.
#' @param select,exclude Member names to copy or to leave out.
#' @param options A list from `sas_copy_options()`, or `NULL`.
#' @param memtype `NULL` (the default, ALL) or `"data"`.
#' @param ... Unsupported PROC COPY options (fail loud).
#' @return A `sasonr_copy_plan` for [sas_proc_step()].
#' @rdname sas_proc_copy
#' @export
sas_proc_copy <- function(
  inlib,
  outlib,
  select = NULL,
  exclude = NULL,
  options = NULL
) {
  if (!rlang::is_string(inlib) || !rlang::is_string(outlib)) {
    rlang::abort(
      "`inlib` and `outlib` of `sas_proc_copy()` must be library names.",
      class = "sasonr_error"
    )
  }
  if (!is.null(select) && !is.null(exclude)) {
    rlang::abort(
      "`select` and `exclude` of `sas_proc_copy()` cannot both be given.",
      class = "sasonr_error"
    )
  }
  if (!is.null(select) && (!is.character(select) || anyNA(select))) {
    rlang::abort(
      "`select` of `sas_proc_copy()` must be a character vector.",
      class = "sasonr_error"
    )
  }
  if (!is.null(exclude) && (!is.character(exclude) || anyNA(exclude))) {
    rlang::abort(
      "`exclude` of `sas_proc_copy()` must be a character vector.",
      class = "sasonr_error"
    )
  }
  if (!is.null(options)) {
    if (!is.list(options) || length(setdiff(names(options), "memtype"))) {
      rlang::abort("unsupported `options` of `sas_proc_copy()`", class = "sasonr_error")
    }
    if (
      !is.null(options$memtype) &&
        (!rlang::is_string(options$memtype) || !identical(tolower(options$memtype), "data"))
    ) {
      rlang::abort("unsupported `memtype` of `sas_copy_options()`", class = "sasonr_error")
    }
  }
  structure(
    list(inlib = inlib, outlib = outlib, select = select, exclude = exclude, options = options),
    class = "sasonr_copy_plan"
  )
}

# Apply a PROC COPY plan to a session (sas_proc_step()'s COPY branch).
copy_plan_apply <- function(session, plan, .sas_src = NULL) {
  check_session(session)
  if (!is.null(.sas_src) && !inherits(.sas_src, "sas_src")) {
    rlang::abort("`.sas_src` must come from `sas_src()`.", class = "sasonr_error")
  }
  inlib <- plan$inlib
  outlib <- plan$outlib
  select <- plan$select
  exclude <- plan$exclude
  options <- plan$options
  # Transitional: the verb builds the PROC COPY text and runs it through the
  # parser.  The V9 byte-copy path (WP-13 D ③) will call the internal copy
  # function directly instead of going through SAS text.
  text <- if (is.null(.sas_src)) {
    paste0(
      "proc copy in=",
      inlib,
      " out=",
      outlib,
      if (isTRUE(identical(options$memtype, "data"))) " memtype=data" else "",
      ";",
      if (length(select)) paste0(" select ", paste(select, collapse = " "), ";") else "",
      if (length(exclude)) paste0(" exclude ", paste(exclude, collapse = " "), ";") else "",
      " run;"
    )
  } else {
    .sas_src$text
  }
  line <- if (is.null(.sas_src)) 1L else .sas_src$lines[1]
  script_submit(session, text, line, src = .sas_src)
  invisible(session)
}

#' @rdname sas_proc_copy
#' @export
sas_copy_options <- function(memtype = NULL, ...) {
  dots <- list(...)
  if (length(dots)) {
    rlang::abort(
      paste0("unsupported PROC COPY option ", names(dots)[1]),
      class = "sasonr_error"
    )
  }
  if (!is.null(memtype)) {
    if (!rlang::is_string(memtype) || !identical(tolower(memtype), "data")) {
      rlang::abort(
        "`memtype` of `sas_copy_options()` must be \"data\" or NULL.",
        class = "sasonr_error"
      )
    }
    memtype <- "data"
  }
  list(memtype = memtype)
}
