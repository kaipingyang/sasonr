#' The libraries of a session in the Connections pane
#'
#' `sas_connect()` shows a session in the Connections pane of RStudio, like
#' the libraries window of a SAS client: the libraries of the session (WORK,
#' SASHELP and the librefs that LIBNAME statements assigned), the data sets
#' of each library and the variables of each data set with their type and
#' length (`Char 8`, `Num 8`), format and label. The preview of a data set
#' shows its first rows as [sas_view()] shows them: each value written with
#' the format of its variable. `sas_disconnect()` takes
#' the session out of the pane; the session itself stays open and keeps its
#' data sets.
#'
#' In an interactive R session in RStudio every session made with
#' [sas_session()] is shown in the pane by itself, and the pane is refreshed
#' at the end of each submission, so that new WORK data sets appear.
#' [sas_session_close()] takes the session out of the pane, and so does
#' removing the session (once R has collected it).
#' `options(sasonr.connections = FALSE)` turns that off (see [sasonr_ide]);
#' `sas_connect()` still shows the session. With
#' `options(sasonr.connections = TRUE)` in an R session without a Connections
#' pane, [sas_session()] makes the session as usual, and each submission to
#' it stops with an error before anything runs; so does `sas_connect()`.
#'
#' SASHELP is listed only when a SASHELP directory is set with
#' `options(sasonr.sashelp_dir)` or the environment variable
#' `SASONR_SASHELP_DIR`, and it lists the members that sasonr can read from
#' that directory. For a member stored as a `.sas7bdat` file, the variables
#' come from its column attribute file and the preview reads only the rows it
#' shows.
#'
#' Members of a LIBNAME library are read from their files: the variables from
#' the file's header, the preview from its first rows. Where the file does
#' not give the length of a variable, the type shows without it (`Char`,
#' `Num`). A member of a transport file with several members has no preview.
#'
#' The pane only reads the session: its data sets, their metadata and the
#' results are not changed. In a session that is not interactive (`Rscript`,
#' tests) and while knitr renders a document, `sas_connect()` and
#' `sas_disconnect()` do nothing.
#'
#' Positron does not show the connections of R packages in its default Data
#' Connections pane, and VS Code has no Connections pane; see [sasonr_ide].
#'
#' @param session A session from [sas_session()].
#' @return `TRUE` when the Connections pane was called, `FALSE` otherwise,
#'   invisibly.
#' @examples
#' s <- sas_session()
#' sas_run(
#'   "
#' data trial;
#'   input id arm $ dose;
#'   label dose = 'Dose (mg)';
#'   datalines;
#' 1 A 10
#' 2 B 20
#' ;
#' run;
#' ",
#'   session = s
#' )
#' sas_connect(s)
#' sas_disconnect(s)
#' sas_session_close(s)
#' @seealso [sas_work()] and [sas_meta()] for the data sets and their
#'   metadata, [sasonr_ide] for the options.
#' @export
sas_connect <- function(session) {
  check_session(session)
  if (!ide_conn_can_call()) {
    return(invisible(FALSE))
  }
  caps <- ide_caps()
  if (!isTRUE(caps$connections_observer)) {
    sasonr_abort(
      paste0(
        "sas_connect() needs ",
        ide_cap_text[["connections_observer"]],
        ", which this R session (",
        caps$ide,
        ") does not offer."
      ),
      "sasonr_ide_unavailable"
    )
  }
  invisible(ide_conn_open(session, caps))
}

#' @rdname sas_connect
#' @export
sas_disconnect <- function(session) {
  check_session(session)
  invisible(ide_conn_close(session$id))
}

# Libraries / Explorer (spec 13 section 8): the model lists the libraries of
# a session, the members of a library, the variables of a member and the
# first rows of a member; the adapter registers the session with the
# connection observer of the IDE (getOption("connectionObserver"), the
# RStudio connections contract) and refreshes it after each submission.  The
# model only reads the session.  The members of LIBNAME libraries and of
# SASHELP are read from their files without the session's read cache
# (lib_member() would add them to the session).
#
# The pane holds the session id only: the callbacks find the session through
# a weak reference (ide_env$conn_refs), so a session the user no longer
# holds is collected, its finalizer closes it and the connection is closed
# ("session_closed").

# The sessions shown in the pane, by session id: list(type, host); weak
# references to them, by session id; the members of transport files, by path
# (with the size and time of the file they were read from).
ide_env$connections <- list()
ide_env$conn_refs <- list()
ide_env$xpt <- list()

ide_conn_type <- "sasonr"

# The library and member types of the pane (RStudio's "schema" and "table",
# which have icons of their own).
ide_conn_object_types <- function() {
  list(schema = list(contains = list(table = list(contains = "data"))))
}

# Whether IDE calls may be made: interactive, not in knitr, IDE features not
# turned off.  An invalid setting stops here.
ide_conn_can_call <- function() {
  if (isFALSE(ide_setting("sasonr.ide", "SASONR_IDE"))) {
    return(FALSE)
  }
  caps <- ide_caps()
  isTRUE(caps$interactive) && !isTRUE(caps$knitr)
}

# Model ------------------------------------------------------------------------

# The libraries: WORK, SASHELP when its directory is set, then the librefs.
ide_conn_libraries <- function(session) {
  libs <- c(
    "WORK",
    if (ide_conn_sashelp_on()) "SASHELP",
    sort(toupper(names(session$libs)))
  )
  data.frame(name = libs, type = rep("schema", length(libs)), stringsAsFactors = FALSE)
}

ide_conn_sashelp_on <- function() {
  dir <- sashelp_dir()
  nzchar(dir) && dir.exists(dir)
}

# The members of library `lib` (upper case, sorted).
ide_conn_members <- function(session, lib) {
  key <- tolower(lib)
  mem <- if (key == "work") {
    work_members(session)
  } else if (key == "sashelp") {
    ide_conn_sashelp_members()
  } else {
    ide_conn_lib_members(ide_conn_lib(session, key))
  }
  mem <- sort(toupper(mem))
  data.frame(name = mem, type = rep("table", length(mem)), stringsAsFactors = FALSE)
}

# The members of the SASHELP directory that sasonr reads (sashelp.R): an
# .rds file, or a .sas7bdat file with its <member>_meta.csv.
ide_conn_sashelp_members <- function() {
  if (!ide_conn_sashelp_on()) {
    return(character())
  }
  files <- list.files(sashelp_dir())
  rds <- sub("[.]rds$", "", files[grepl("[.]rds$", files)])
  sas <- sub("[.]sas7bdat$", "", files[grepl("[.]sas7bdat$", files)])
  sas <- sas[paste0(sas, "_meta.csv") %in% files]
  unique(tolower(c(rds, sas)))
}

ide_conn_lib <- function(session, key) {
  lib <- session$libs[[key]]
  if (is.null(lib)) {
    rlang::abort(
      paste0("The library ", toupper(key), " is not assigned in the session."),
      class = "sasonr_error"
    )
  }
  lib
}

ide_conn_lib_members <- function(lib) {
  if (identical(lib$engine, "XPORT")) {
    return(vapply(ide_conn_xpt_meta(lib$path)$members, function(m) tolower(m$name), ""))
  }
  files <- list.files(lib$path, pattern = "[.]sas7bdat$", ignore.case = TRUE)
  tolower(sub("[.]sas7bdat$", "", files, ignore.case = TRUE))
}

# The members of a transport file (xpt_meta()), read once per version of the
# file (its size and modification time).
ide_conn_xpt_meta <- function(path) {
  # (a library assigned to a file that is not written yet has no members)
  if (!file.exists(path)) {
    return(list(members = list()))
  }
  info <- file.info(path)
  stamp <- paste(info$size, as.numeric(info$mtime))
  got <- ide_env$xpt[[path]]
  if (!is.null(got) && identical(got$stamp, stamp)) {
    return(got$meta)
  }
  meta <- xpt_meta(path)
  ide_env$xpt[[path]] <- list(stamp = stamp, meta = meta)
  meta
}

# The variables of member `member` of library `lib`, in their order: a data
# frame (name, type) with the type text of the pane.
ide_conn_columns <- function(session, lib, member) {
  v <- ide_conn_vars(session, tolower(lib), tolower(member))
  data.frame(
    name = v$name,
    type = ide_conn_type_text(v$type, v$len, v$format, v$label),
    stringsAsFactors = FALSE
  )
}

# The type text of a variable: "Char 8" / "Num 8", then the format and the
# label in quotes (a quote in it doubled) when it has them.  A length that is
# not known (NA) is left out.
ide_conn_type_text <- function(type, len, format, label) {
  txt <- ifelse(type == "char", "Char", "Num")
  txt <- ifelse(is.na(len), txt, paste(txt, len))
  txt <- ifelse(nzchar(format), paste(txt, toupper(format)), txt)
  ifelse(nzchar(label), paste0(txt, ' "', gsub('"', '""', label, fixed = TRUE), '"'), txt)
}

# The variables of a member: list(name, type, len, format, label), the names
# in display case.
ide_conn_vars <- function(session, key, mem) {
  if (key == "work") {
    m <- meta_list(session$meta[[mem]])
    if (!exists(mem, envir = session$work, inherits = FALSE) || is.null(m)) {
      rlang::abort(paste0("WORK.", toupper(mem), " does not exist."), class = "sasonr_error")
    }
    cv <- contents_vars(m)
    return(list(name = cv$disp, type = cv$type, len = cv$len, format = cv$fmt, label = cv$label))
  }
  if (key == "sashelp") {
    return(ide_conn_sashelp_vars(mem))
  }
  lib <- ide_conn_lib(session, key)
  if (identical(lib$engine, "XPORT")) {
    v <- ide_conn_xpt_member(lib, mem)$vars
    return(list(name = v$name, type = v$type, len = v$len, format = v$format, label = v$label))
  }
  ide_conn_df_vars(haven::read_sas(ide_conn_sas7bdat(lib$path, mem), n_max = 0L))
}

ide_conn_xpt_member <- function(lib, mem) {
  members <- ide_conn_xpt_meta(lib$path)$members
  k <- match(mem, vapply(members, function(m) tolower(m$name), ""))
  if (is.na(k)) {
    rlang::abort(
      paste0("The member ", toupper(mem), " is not in the library."),
      class = "sasonr_error"
    )
  }
  members[[k]]
}

ide_conn_sas7bdat <- function(dir, mem) {
  files <- list.files(dir, pattern = "[.]sas7bdat$", ignore.case = TRUE)
  f <- files[tolower(sub("[.]sas7bdat$", "", files, ignore.case = TRUE)) == mem]
  if (!length(f)) {
    rlang::abort(
      paste0("The member ", toupper(mem), " is not in the library."),
      class = "sasonr_error"
    )
  }
  file.path(dir, f[[1]])
}

# The variables of a SASHELP member: from its column attribute file (the
# data are not read), or from the .rds data frame (an R object is read as a
# whole).
ide_conn_sashelp_vars <- function(mem) {
  f <- sashelp_files(mem)
  if (is.null(f)) {
    rlang::abort(
      paste0("SASHELP.", toupper(mem), " is not in the SASHELP directory."),
      class = "sasonr_error"
    )
  }
  if (!is.null(f$rds)) {
    d <- readRDS(f$rds)
    cv <- contents_vars(meta_list(sas_descriptor(d)))
    return(list(name = names(d), type = cv$type, len = cv$len, format = cv$fmt, label = cv$label))
  }
  m <- utils::read.csv(f$meta, stringsAsFactors = FALSE, colClasses = "character")
  if (!is.null(m$varnum)) {
    m <- m[order(as.integer(m$varnum)), , drop = FALSE]
  }
  na_blank <- function(x) ifelse(is.na(x), "", x)
  list(
    name = m$name,
    type = m$type,
    len = as.integer(m$length),
    format = na_blank(m$format %||% rep("", nrow(m))),
    label = na_blank(m$label %||% rep("", nrow(m)))
  )
}

# The variables of a data frame read with haven (its column attributes): the
# length when haven gives it (the `width` of its `haven_meta` attribute),
# else NA.
ide_conn_df_vars <- function(df) {
  text_attr <- function(x) {
    if (is.character(x) && length(x) == 1L && !is.na(x)) x else ""
  }
  one <- function(x) {
    meta <- attr(x, "haven_meta", exact = TRUE)
    width <- attr(meta, "width", exact = TRUE)
    fmt <- text_attr(attr(x, "format.sas", exact = TRUE))
    if (!nzchar(fmt)) {
      fmt <- text_attr(attr(meta, "format", exact = TRUE))
    }
    list(
      len = if (is.numeric(width) && length(width) == 1L) as.integer(width) else NA_integer_,
      format = fmt,
      label = text_attr(attr(x, "label", exact = TRUE))
    )
  }
  a <- lapply(df, one)
  list(
    name = names(df),
    type = unname(ifelse(vapply(df, is.character, TRUE), "char", "num")),
    len = unname(vapply(a, `[[`, 1L, "len")),
    format = unname(vapply(a, `[[`, "", "format")),
    label = unname(vapply(a, `[[`, "", "label"))
  )
}

# The first `n` rows of a member as the table viewer shows them: the display
# copy of sas_view() (ide_view_model(): names in display case, values
# written with their formats, labels as column labels).  A member of a
# transport file with several members gives no rows (haven reads the first
# member only).
ide_conn_preview <- function(session, lib, member, n) {
  n <- max(0L, as.integer(n))
  src <- ide_conn_member(session, tolower(lib), tolower(member), n)
  ide_view_model(src$cols, src$vars, session$formats, src$nobs)
}

# The first `n` rows of member `mem` of library `key` (lower case) and its
# variables: list(cols (in variable order), vars (as ide_view_model() reads
# them), nobs (the number of rows read)).
ide_conn_member <- function(session, key, mem, n) {
  if (key == "work") {
    d <- get0(mem, envir = session$work, inherits = FALSE)
    m <- meta_list(session$meta[[mem]])
    if (is.null(d) || is.null(m)) {
      rlang::abort(paste0("WORK.", toupper(mem), " does not exist."), class = "sasonr_error")
    }
    d <- utils::head(d, n)
    return(list(cols = unname(as.list(d)[m$vars]), vars = ide_view_meta_vars(m), nobs = nrow(d)))
  }
  df <- if (key == "sashelp") {
    ide_conn_sashelp_rows(mem, n)
  } else {
    lib <- ide_conn_lib(session, key)
    if (identical(lib$engine, "XPORT")) {
      ide_conn_xpt_rows(lib, mem, n)
    } else {
      haven::read_sas(ide_conn_sas7bdat(lib$path, mem), n_max = n)
    }
  }
  v <- ide_conn_vars(session, key, mem)
  k <- match(tolower(v$name), tolower(names(df)))
  if (anyNA(k)) {
    rlang::abort(
      paste0("The rows of ", toupper(key), ".", toupper(mem), " do not match its variables."),
      class = "sasonr_internal_error"
    )
  }
  fmt <- lapply(seq_along(v$name), function(j) {
    attr_fmt_spec(v$format[[j]], "format", v$name[[j]])
  })
  list(
    cols = lapply(unname(as.list(df)[k]), haven_tagged_missing),
    vars = list(name = v$name, type = v$type, fmt = fmt, label = v$label),
    nobs = nrow(df)
  )
}

ide_conn_xpt_rows <- function(lib, mem, n) {
  meta <- ide_conn_xpt_meta(lib$path)
  v <- ide_conn_xpt_member(lib, mem)$vars
  if (length(meta$members) != 1L) {
    empty <- lapply(v$type, function(t) if (t == "char") character() else numeric())
    return(tibble::as_tibble(stats::setNames(empty, v$name)))
  }
  d <- haven::read_xpt(lib$path, n_max = n)
  names(d) <- v$name
  d
}

# The first `n` rows of a SASHELP member; of a .sas7bdat member only those
# rows are read.
ide_conn_sashelp_rows <- function(mem, n) {
  f <- sashelp_files(mem)
  if (is.null(f)) {
    rlang::abort(
      paste0("SASHELP.", toupper(mem), " is not in the SASHELP directory."),
      class = "sasonr_error"
    )
  }
  if (!is.null(f$rds)) {
    return(utils::head(readRDS(f$rds), n))
  }
  d <- haven::read_sas(f$sas7bdat, n_max = n)
  v <- ide_conn_sashelp_vars(mem)
  k <- match(tolower(names(d)), tolower(v$name))
  names(d)[!is.na(k)] <- v$name[k[!is.na(k)]]
  d
}

# Adapter ----------------------------------------------------------------------

# The session of id `id`, or NULL when it is gone.
ide_conn_session <- function(id) {
  ref <- ide_env$conn_refs[[id]]
  if (is.null(ref)) {
    return(NULL)
  }
  rlang::wref_key(ref)
}

# A callback of the pane for the session of id `id`: `fun(session, ...)`.
# When the session is gone, the connection is closed and the answer is
# `empty`; an error gives one warning (ide_warn_once()) and `empty`.  The
# pane never gets an R error.
ide_conn_callback <- function(id, fun, empty) {
  force(id)
  force(fun)
  force(empty)
  function(...) {
    tryCatch(
      {
        session <- ide_conn_session(id)
        if (is.null(session)) {
          ide_conn_close(id)
          return(empty)
        }
        fun(session, ...)
      },
      error = function(e) {
        ide_warn_once("connections", conditionMessage(e))
        empty
      }
    )
  }
}

ide_conn_empty <- function() {
  data.frame(name = character(), type = character(), stringsAsFactors = FALSE)
}

# The functions the pane calls for the session of id `id`; they hold the id,
# never the session.
ide_conn_functions <- function(id) {
  list(
    listObjects = ide_conn_callback(
      id,
      function(session, ...) {
        a <- list(...)
        if (is.null(a$schema)) {
          ide_conn_libraries(session)
        } else {
          ide_conn_members(session, a$schema)
        }
      },
      ide_conn_empty()
    ),
    listColumns = ide_conn_callback(
      id,
      function(session, ...) {
        a <- list(...)
        ide_conn_columns(session, a$schema, a$table)
      },
      ide_conn_empty()
    ),
    previewObject = ide_conn_callback(
      id,
      function(session, rowLimit, ...) {
        a <- list(...)
        ide_conn_preview(session, a$schema, a$table, rowLimit)
      },
      data.frame()
    ),
    # the disconnect button: whatever the settings, the IDE is there
    disconnect = function() ide_conn_close(id, force = TRUE),
    results = ide_conn_callback(id, function(session) sas_results(session), NULL)
  )
}

# Register `session` with the connection observer.  TRUE when the call did
# not fail.
ide_conn_open <- function(session, caps = ide_caps()) {
  observer <- getOption("connectionObserver")
  if (is.null(observer)) {
    return(FALSE)
  }
  id <- session$id
  ide_env$conn_refs[[id]] <- rlang::new_weakref(session)
  fns <- ide_conn_functions(id)
  ok <- FALSE
  ide_call(
    function() {
      observer$connectionOpened(
        type = ide_conn_type,
        host = id,
        displayName = paste("sasonr", id),
        connectCode = "library(sasonr)\ns <- sas_session()",
        disconnect = fns$disconnect,
        listObjectTypes = ide_conn_object_types,
        listObjects = fns$listObjects,
        listColumns = fns$listColumns,
        previewObject = fns$previewObject,
        actions = list(Results = list(icon = "", callback = fns$results)),
        # required by the contract (RStudio's observer has no default for it):
        # an object that names the session and holds no reference to it
        connectionObject = structure(list(id = id), class = "sasonr_connection")
      )
      ok <<- TRUE
    },
    .feature = "connections",
    .caps = caps
  )
  if (ok) {
    ide_env$connections[[id]] <- list(type = ide_conn_type, host = id)
  } else {
    ide_env$conn_refs[[id]] <- NULL
  }
  ok
}

# Take the session of id `id` out of the pane (when it is shown): the record
# is always dropped; the observer is called in an interactive session that
# is not rendering with knitr, and (unless `force`) with the IDE features
# not turned off.
ide_conn_close <- function(id, force = FALSE) {
  con <- ide_env$connections[[id]]
  ide_env$conn_refs[[id]] <- NULL
  if (is.null(con)) {
    return(FALSE)
  }
  ide_env$connections[[id]] <- NULL
  observer <- getOption("connectionObserver")
  if (is.null(observer)) {
    return(FALSE)
  }
  if (
    !force && isFALSE(tryCatch(ide_setting("sasonr.ide", "SASONR_IDE"), error = function(e) FALSE))
  ) {
    return(FALSE)
  }
  ok <- FALSE
  ide_call(
    function() {
      observer$connectionClosed(type = con$type, host = con$host)
      ok <<- TRUE
    },
    .feature = "connections"
  )
  ok
}

# Tell the observer that the libraries of the session may have changed.
ide_conn_update <- function(session) {
  con <- ide_env$connections[[session$id]]
  observer <- getOption("connectionObserver")
  if (is.null(con) || is.null(observer)) {
    return(FALSE)
  }
  ide_call(
    function() observer$connectionUpdated(type = con$type, host = con$host, hint = ""),
    .feature = "connections"
  )
  TRUE
}

# The subscribers (ide_hooks.R).

# "session_opened": show a session of the user in the pane.  An explicit
# TRUE without the capability does not stop sas_session() (the session would
# be lost); the first submission stops instead (ide_conn_on_start()).
ide_conn_on_open <- function(session) {
  if (!isTRUE(session$user)) {
    return(FALSE)
  }
  on <- tryCatch(ide_feature_on("connections"), sasonr_ide_unavailable = function(e) FALSE)
  if (on) {
    ide_conn_open(session)
  }
  FALSE
}

# "program_started": an explicit TRUE without the capability stops the
# submission before it runs.
ide_conn_on_start <- function(session) {
  if (isTRUE(session$user)) {
    tryCatch(
      ide_feature_on("connections"),
      sasonr_ide_unavailable = function(e) {
        class(e) <- c("sasonr_hook_stop", class(e))
        stop(e)
      }
    )
  }
  FALSE
}

# "program_finished": refresh the pane.
ide_conn_on_finish <- function(session) {
  if (!is.null(ide_env$connections[[session$id]]) && ide_conn_can_call()) {
    ide_conn_update(session)
  }
  FALSE
}

# "session_closed": take the session out of the pane.
ide_conn_on_close <- function(session) {
  ide_conn_close(session$id)
  FALSE
}
