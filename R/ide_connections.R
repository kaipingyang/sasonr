#' The libraries of a session in the Connections pane
#'
#' `sas_connect()` shows a session in the Connections pane of RStudio, like
#' the libraries window of a SAS client: the libraries of the session (WORK,
#' SASHELP and the librefs that LIBNAME statements assigned), the data sets
#' of each library and the variables of each data set with their type and
#' length (`Char 8`, `Num 8`), format and label. The preview of a data set
#' shows its first rows as [sas_work()] gives them (trailing blanks of
#' character values removed). `sas_disconnect()` takes the session out of the
#' pane; the session itself stays open and keeps its data sets.
#'
#' In an interactive R session in RStudio every session made with
#' [sas_session()] is shown in the pane by itself, and the pane is refreshed
#' at the end of each submission, so that new WORK data sets appear.
#' [sas_session_close()] takes the session out of the pane.
#' `options(sasonr.connections = FALSE)` turns that off (see [sasonr_ide]);
#' `sas_connect()` still shows the session. With
#' `options(sasonr.connections = TRUE)` in an R session without a Connections
#' pane, [sas_session()] and each submission stop with an error before
#' anything runs.
#'
#' SASHELP is listed only when a SASHELP directory is set with
#' `options(sasonr.sashelp_dir)` or the environment variable
#' `SASONR_SASHELP_DIR`, and it lists the members that sasonr can read from
#' that directory. For a member stored as a `.sas7bdat` file, the variables
#' come from its column attribute file and the preview reads only the rows it
#' shows.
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
  if (!ide_conn_can_call()) {
    return(invisible(FALSE))
  }
  invisible(ide_conn_close(session))
}

# Libraries / Explorer (spec 13 section 8): the model lists the libraries of
# a session, the members of a library, the variables of a member and the
# first rows of a member; the adapter registers the session with the
# connection observer of the IDE (getOption("connectionObserver"), the
# RStudio connections contract) and refreshes it after each submission.  The
# model only reads the session.  The members of LIBNAME libraries and of
# SASHELP are read from their files without the session's read cache
# (lib_member() would add them to the session).

# The sessions shown in the pane, by session id: list(type, host).
ide_env$connections <- list()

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
    ls(session$work)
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
    rlang::abort(paste0("The library ", toupper(key), " is not assigned in the session."))
  }
  lib
}

ide_conn_lib_members <- function(lib) {
  if (identical(lib$engine, "XPORT")) {
    return(vapply(xpt_meta(lib$path)$members, function(m) tolower(m$name), ""))
  }
  sub("[.]sas7bdat$", "", list.files(lib$path, pattern = "[.]sas7bdat$", ignore.case = TRUE))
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
# label in quotes when it has them.  A length that is not known (NA) is left
# out.
ide_conn_type_text <- function(type, len, format, label) {
  txt <- ifelse(type == "char", "Char", "Num")
  txt <- ifelse(is.na(len), txt, paste(txt, len))
  txt <- ifelse(nzchar(format), paste(txt, toupper(format)), txt)
  ifelse(nzchar(label), paste0(txt, ' "', label, '"'), txt)
}

# The variables of a member: list(name, type, len, format, label), the names
# in display case.
ide_conn_vars <- function(session, key, mem) {
  if (key == "work") {
    m <- session$meta[[mem]]
    if (!exists(mem, envir = session$work, inherits = FALSE) || is.null(m)) {
      rlang::abort(paste0("WORK.", toupper(mem), " does not exist."))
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
  df <- haven::read_sas(ide_conn_sas7bdat(lib$path, mem), n_max = 0L)
  ide_conn_df_vars(df, len = FALSE)
}

ide_conn_xpt_member <- function(lib, mem) {
  members <- xpt_meta(lib$path)$members
  k <- match(mem, vapply(members, function(m) tolower(m$name), ""))
  if (is.na(k)) {
    rlang::abort(paste0("The member ", toupper(mem), " is not in the library."))
  }
  members[[k]]
}

ide_conn_sas7bdat <- function(dir, mem) {
  files <- list.files(dir, pattern = "[.]sas7bdat$", ignore.case = TRUE)
  f <- files[tolower(sub("[.]sas7bdat$", "", files, ignore.case = TRUE)) == mem]
  if (!length(f)) {
    rlang::abort(paste0("The member ", toupper(mem), " is not in the library."))
  }
  file.path(dir, f[[1]])
}

# The variables of a SASHELP member: from its column attribute file (the
# data are not read), or from the .rds data frame.
ide_conn_sashelp_vars <- function(mem) {
  f <- sashelp_files(mem)
  if (is.null(f)) {
    rlang::abort(paste0("SASHELP.", toupper(mem), " is not in the SASHELP directory."))
  }
  if (!is.null(f$rds)) {
    d <- readRDS(f$rds)
    m <- meta_from_df(d)
    cv <- contents_vars(m)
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

# The variables of a data frame read with haven (its column attributes); the
# length is not in them.
ide_conn_df_vars <- function(df, len = TRUE) {
  attr_text <- function(x, a) {
    v <- attr(x, a, exact = TRUE)
    if (is.character(v) && length(v) == 1L && !is.na(v)) v else ""
  }
  list(
    name = names(df),
    type = ifelse(vapply(df, is.character, TRUE), "char", "num"),
    len = rep(NA_integer_, ncol(df)),
    format = unname(vapply(df, attr_text, "", "format.sas")),
    label = unname(vapply(df, attr_text, "", "label"))
  )
}

# The first `n` rows of a member as sas_work() gives them: names in display
# case, trailing blanks of character values removed.
ide_conn_preview <- function(session, lib, member, n) {
  key <- tolower(lib)
  mem <- tolower(member)
  n <- max(0L, as.integer(n))
  df <- if (key == "work") {
    d <- get0(mem, envir = session$work, inherits = FALSE)
    if (is.null(d)) {
      rlang::abort(paste0("WORK.", toupper(mem), " does not exist."))
    }
    d <- utils::head(d, n)
    names(d) <- work_disp_names(names(d), session$meta[[mem]], mem)
    d
  } else if (key == "sashelp") {
    ide_conn_sashelp_rows(mem, n)
  } else {
    lib <- ide_conn_lib(session, key)
    if (identical(lib$engine, "XPORT")) {
      d <- haven::read_xpt(lib$path, n_max = n)
      names(d) <- ide_conn_xpt_member(lib, mem)$vars$name
      d
    } else {
      haven::read_sas(ide_conn_sas7bdat(lib$path, mem), n_max = n)
    }
  }
  cols <- lapply(df, function(x) {
    attributes(x) <- NULL
    if (is.character(x)) sas_rt_rtrim(x) else x
  })
  # a plain data frame (no attributes of the file or of a tibble)
  data.frame(cols, check.names = FALSE, stringsAsFactors = FALSE)
}

# The first `n` rows of a SASHELP member; of a .sas7bdat member only those
# rows are read.
ide_conn_sashelp_rows <- function(mem, n) {
  f <- sashelp_files(mem)
  if (is.null(f)) {
    rlang::abort(paste0("SASHELP.", toupper(mem), " is not in the SASHELP directory."))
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

# A callback of the pane: an error gives one warning (ide_warn_once()) and
# the value `empty`; the pane never gets an R error.
ide_conn_guard <- function(fun, empty) {
  force(fun)
  function(...) {
    tryCatch(fun(...), error = function(e) {
      ide_warn_once("connections", conditionMessage(e))
      empty
    })
  }
}

ide_conn_empty <- function() {
  data.frame(name = character(), type = character(), stringsAsFactors = FALSE)
}

# Register `session` with the connection observer.  TRUE when the call did
# not fail.
ide_conn_open <- function(session, caps = ide_caps()) {
  observer <- getOption("connectionObserver")
  if (is.null(observer)) {
    return(FALSE)
  }
  host <- session$id
  list_objects <- function(...) {
    a <- list(...)
    if (is.null(a$schema)) {
      ide_conn_libraries(session)
    } else {
      ide_conn_members(session, a$schema)
    }
  }
  list_columns <- function(...) {
    a <- list(...)
    ide_conn_columns(session, a$schema, a$table)
  }
  preview <- function(rowLimit, ...) {
    a <- list(...)
    ide_conn_preview(session, a$schema, a$table, rowLimit)
  }
  ok <- FALSE
  ide_call(
    function() {
      observer$connectionOpened(
        type = ide_conn_type,
        host = host,
        displayName = paste("sasonr", host),
        connectCode = "library(sasonr)\ns <- sas_session()",
        disconnect = function() sas_disconnect(session),
        listObjectTypes = ide_conn_object_types,
        listObjects = ide_conn_guard(list_objects, ide_conn_empty()),
        listColumns = ide_conn_guard(list_columns, ide_conn_empty()),
        previewObject = ide_conn_guard(preview, data.frame()),
        actions = list(
          Results = list(icon = "", callback = function() sas_results(session))
        ),
        connectionObject = session
      )
      ok <<- TRUE
    },
    .feature = "connections",
    .caps = caps
  )
  if (ok) {
    ide_env$connections[[host]] <- list(type = ide_conn_type, host = host)
  }
  ok
}

# Tell the observer that the session is closed (when it is shown).
ide_conn_close <- function(session) {
  con <- ide_env$connections[[session$id]]
  if (is.null(con)) {
    return(FALSE)
  }
  ide_env$connections[[session$id]] <- NULL
  observer <- getOption("connectionObserver")
  if (is.null(observer)) {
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

# Whether the connections feature is on; an explicit TRUE without the
# capability stops the caller (sas_session() or a submission) here.
ide_conn_feature_on <- function() {
  tryCatch(
    ide_feature_on("connections"),
    sasonr_ide_unavailable = function(e) {
      class(e) <- c("sasonr_hook_stop", class(e))
      stop(e)
    }
  )
}

# "session_opened": show a session of the user in the pane.
ide_conn_on_open <- function(session) {
  if (!isTRUE(session$user) || !ide_conn_feature_on()) {
    return(FALSE)
  }
  ide_conn_open(session)
  FALSE
}

# "program_started": an explicit TRUE without the capability stops the
# submission before it runs.
ide_conn_on_start <- function(session) {
  if (isTRUE(session$user)) {
    ide_conn_feature_on()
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
  ide_conn_close(session)
  FALSE
}
