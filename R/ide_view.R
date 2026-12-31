#' View a data set with its formats and labels
#'
#' `sas_view()` opens a data set in the data viewer of the IDE, as a SAS
#' client opens it in its table viewer: each value is written with the format
#' of its variable, and the variable labels are the column labels. The viewer
#' gets a display copy; the data set itself is not changed.
#'
#' The display copy is a data frame of character columns, one per variable,
#' named by the variable names:
#'
#' * A value of a variable with a format is the text that `PUT()` with that
#'   format writes. User formats come from the format catalog of the session
#'   (PROC FORMAT steps), of the program for a [sas_run()] result, or from
#'   `.settings`.
#' * A number without a format is written with the BEST12. format.
#' * The text of a number has no leading or trailing blanks (numeric formats
#'   right-justify their text in the format width; the padding is removed).
#'   The text of a character value keeps its leading blanks, as `PUT()`
#'   writes them; its trailing blanks are removed.
#' * A missing number is `.`; a special missing value is its letter (`A`,
#'   `_`), as `PUT()` writes it; a missing character value is blank.
#' * A variable label is the `label` attribute of its column. RStudio shows
#'   it under the column name, Positron when the pointer is on the column
#'   name; VS Code does not show it.
#'
#' Because every column is text, the viewer sorts and filters by the text
#' shown: `10` sorts before `9`, and `01FEB2020` before `01JAN2020`. Use
#' [sas_work()] (or `View()` of it) to sort by the values themselves.
#'
#' Only the first `n` observations are written, 1000 unless
#' `options(sasonr.view_rows = )` says otherwise. When the data set has
#' more, `sas_view()` says so in a message, the title of the viewer reads
#' `WORK.TRIAL (first 1000 of 52000)`, and the returned copy holds those
#' rows only. `n = Inf` writes all of them, which takes time for large data
#' sets.
#'
#' A format that sasonr does not support, or that strict mode does not
#' accept (see [sasonr_strict]), stops with an error, as in a program.
#'
#' In a session that is not interactive (`Rscript`, tests), while knitr
#' renders a document and with `options(sasonr.ide = FALSE)`, `sas_view()`
#' does not open the viewer and only returns the display copy. When the IDE
#' call fails, `sas_view()` gives a warning of class `sasonr_ide_warning` and
#' returns the display copy.
#'
#' The viewer is the `View()` that R finds on the search path outside the
#' global environment (the one of RStudio or Positron, else
#' `utils::View()`). A `View()` that calls `sas_view()` again is not
#' followed: the viewer stays closed, with the same warning.
#'
#' @param x A session from [sas_session()], the result of [sas_run()], the
#'   result of a procedure (its output data sets, `res@out`), or a data
#'   frame whose columns carry the attributes that [sas_work_add()] reads
#'   (`label`, `format.sas`).
#' @param member The data set: `"trial"` (a WORK member) or
#'   `"libref.member"` for a session (WORK, SASHELP or a library of a LIBNAME
#'   statement). For a program or procedure result, the name of one of its
#'   data sets; `NULL` for the only one. Not used for a data frame.
#' @param n The number of observations to write: a whole number or `Inf`.
#' @param .settings The user formats: `sas_settings(formats = )`. `NULL`
#'   (the default) uses the format catalog of the session for a session, the
#'   formats of the program for a [sas_run()] result, and no user formats
#'   otherwise.
#' @return The display copy (a data frame), invisibly.
#' @examples
#' s <- sas_session()
#' sas_run(
#'   "
#' proc format;
#'   value $armf 'A' = 'Placebo' 'B' = 'Active';
#' run;
#' data trial;
#'   input id arm $ dose visit;
#'   label dose = 'Dose (mg)' visit = 'Visit date';
#'   format arm $armf. visit date9.;
#'   datalines;
#' 1 A 10 22000
#' 2 B . 22001
#' ;
#' run;
#' ",
#'   session = s
#' )
#' shown <- sas_view(s, "trial")
#' shown
#' attr(shown$dose, "label")
#' sas_session_close(s)
#' @seealso [sas_work()] for the values themselves, [sasonr_ide] for the
#'   options.
#' @export
sas_view <- function(x, member = NULL, n = getOption("sasonr.view_rows", 1000), .settings = NULL) {
  if (!is.null(.settings) && !inherits(.settings, "sasonr_settings")) {
    rlang::abort("`.settings` must come from `sas_settings()`.", class = "sasonr_error")
  }
  if (!is.null(member) && !rlang::is_string(member)) {
    rlang::abort("`member` must be one data set name.", class = "sasonr_error")
  }
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 0 || (is.finite(n) && n != trunc(n))) {
    rlang::abort(
      "`n` (option sasonr.view_rows) must be a whole number of rows or Inf.",
      class = "sasonr_error"
    )
  }
  src <- if (is.data.frame(x)) {
    ide_view_df_source(x, rlang::as_label(substitute(x)))
  } else if (R6::is.R6(x) && inherits(x, "SasSession")) {
    ide_view_session_source(x, member)
  } else if (inherits(x, "sasonr_result")) {
    ide_view_result_source(x, member)
  } else if (inherits(x, "sasonr_proc_result")) {
    ide_view_proc_source(x, member)
  } else {
    rlang::abort(
      "`x` must be a session, a result of sas_run() or of a procedure, or a data frame.",
      class = "sasonr_error"
    )
  }
  catalog <- if (!is.null(.settings)) {
    .settings$formats
  } else if (R6::is.R6(x)) {
    x$formats
  } else if (inherits(x, "sasonr_result")) {
    attr(x, "formats", exact = TRUE) %||% list()
  } else {
    list()
  }
  title <- src$title
  shown <- src$nobs
  if (src$nobs > n) {
    shown <- as.integer(n)
    src$cols <- lapply(src$cols, function(col) col[seq_len(shown)])
    title <- paste0(title, " (first ", shown, " of ", src$nobs, ")")
    cli::cli_inform(
      c(
        "i" = "Showing the first {shown} of {src$nobs} observations of {src$title}.",
        " " = "{.code options(sasonr.view_rows = Inf)} shows all of them."
      ),
      class = c("sasonr_view_rows", "sasonr_message")
    )
  }
  df <- ide_view_model(src$cols, src$vars, catalog, shown)
  ide_view_open(df, title)
  invisible(df)
}

# Table viewer (spec 13 section 8): the model turns the columns of a member
# and its variables into the display copy, with the format engine of PUT()
# (sas_fmt_apply()); the adapter hands the copy to View().  The model
# only reads the member: its values and metadata are not changed.

# The display copy.  `cols`: the columns of the member in variable order;
# `vars`: list(name, type ("char"/"num"), fmt (a list of format specs, NULL
# for none), label ("" for none)); `catalog`: the user formats; `nobs`: the
# number of rows.  The formats pass the same checks as a FORMAT statement
# (check_format(): unknown and, in strict mode, unsupported formats fail
# loud) before any value is written; a format that is not known gets a hint
# where user formats come from.
ide_view_model <- function(cols, vars, catalog, nobs) {
  out <- with_fmt_catalog(catalog, {
    for (f in vars$fmt) {
      if (!is.null(f) && !fmt_known(f)) {
        abort_unsupported(paste0(
          "format ",
          toupper(f$text),
          " (not a format of sasonr, and not a user format of the catalog that sas_view() reads:",
          " view the data set in its session, or give the formats with",
          " .settings = sas_settings(formats = ))"
        ))
      }
      check_format(f, NULL)
    }
    lapply(seq_along(cols), function(j) {
      txt <- ide_view_text(cols[[j]], vars$type[[j]], vars$fmt[[j]])
      if (nzchar(vars$label[[j]])) {
        attr(txt, "label") <- vars$label[[j]]
      }
      txt
    })
  })
  names(out) <- vars$name
  vctrs::new_data_frame(out, n = as.integer(nobs))
}

# The text of one column: PUT() with the variable's format (BEST12. for a
# number without one).  Numbers lose the blanks around the text (the
# right-justification of numeric formats); character values keep their
# leading blanks and lose the trailing ones.  Each distinct value is written
# once (the format engine works value by value); the key keeps apart what
# unique() would merge: the special missing values (one NaN to unique()) and
# 0 and -0.
ide_view_text <- function(x, type, fmt) {
  attributes(x) <- NULL
  if (identical(type, "char")) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    if (!is.null(fmt)) {
      x <- ide_view_put(x, x, fmt)
    }
    return(chr_rtrim(x))
  }
  x <- as.double(x)
  code <- sas_miss_code(x)
  key <- ifelse(is.na(code), sprintf("%a", x), paste0("m", code))
  sub("^ +", "", chr_rtrim(ide_view_put(x, key, fmt)))
}

# sas_fmt_apply() of the distinct values of `x` (by `key`), spread back.
ide_view_put <- function(x, key, fmt) {
  first <- !duplicated(key)
  sas_fmt_apply(x[first], fmt)[match(key, key[first])]
}

# The variables of a member's metadata (session$meta, a result's meta).
ide_view_meta_vars <- function(m) {
  vars <- m$vars %||% character()
  list(
    name = vapply(vars, function(v) m$disp[[v]] %||% v, "", USE.NAMES = FALSE),
    type = vapply(vars, function(v) m$type[[v]], "", USE.NAMES = FALSE),
    fmt = lapply(vars, function(v) m$formats[[v]]),
    label = vapply(vars, function(v) m$labels[[v]] %||% "", "", USE.NAMES = FALSE)
  )
}

# libref and member of a name ("trial", "work.trial", "tr.dm"), lower case.
ide_view_split <- function(member) {
  if (is.null(member)) {
    rlang::abort("`member` must name a data set of the session.", class = "sasonr_error")
  }
  parts <- strsplit(tolower(trimws(member)), ".", fixed = TRUE)[[1]]
  if (length(parts) == 1L) {
    parts <- c("work", parts)
  }
  if (length(parts) != 2L || !all(nzchar(parts))) {
    rlang::abort(
      paste0("`member` must be \"member\" or \"libref.member\", not \"", member, "\"."),
      class = "sasonr_error"
    )
  }
  list(lib = parts[1], mem = parts[2])
}

ide_view_session_source <- function(session, member) {
  nm <- ide_view_split(member)
  if (!nm$lib %in% c("work", "sashelp")) {
    lib <- ide_conn_lib(session, nm$lib)
    if (identical(lib$engine, "XPORT") && length(ide_conn_xpt_meta(lib$path)$members) != 1L) {
      abort_unsupported("viewing a member of a transport file with several members")
    }
  }
  src <- ide_conn_member(session, nm$lib, nm$mem, Inf)
  src$title <- toupper(paste0(nm$lib, ".", nm$mem))
  src
}

ide_view_result_source <- function(x, member) {
  dsn <- names(x$work) %||% character()
  mem <- ide_view_pick(dsn, member, "program result")
  d <- x$work[[mem]]
  m <- x$meta[[mem]]
  list(
    cols = unname(as.list(d)),
    vars = ide_view_meta_vars(m),
    title = paste0("WORK.", toupper(mem)),
    nobs = nrow(d)
  )
}

ide_view_proc_source <- function(x, member) {
  mem <- ide_view_pick(names(x$out) %||% character(), member, "procedure result")
  o <- x$out[[mem]]
  m <- o$meta
  list(
    cols = lapply(m$vars, function(v) o$data[[v]]),
    vars = ide_view_meta_vars(m),
    title = paste0("WORK.", toupper(mem)),
    nobs = vctrs::vec_size(o$data)
  )
}

# The data set `member` of a result (data set names `dsn`): NULL for the
# only one; "work.name" is accepted.
ide_view_pick <- function(dsn, member, what) {
  if (is.null(member)) {
    if (length(dsn) != 1L) {
      rlang::abort(
        paste0(
          "The ",
          what,
          " has ",
          length(dsn),
          " data sets; give `member`",
          if (length(dsn)) paste0(" (", paste(toupper(dsn), collapse = ", "), ")"),
          "."
        ),
        class = "sasonr_error"
      )
    }
    return(dsn)
  }
  nm <- ide_view_split(member)
  if (nm$lib != "work" || !nm$mem %in% dsn) {
    rlang::abort(
      paste0("The ", what, " has no data set ", toupper(member), "."),
      class = "sasonr_error"
    )
  }
  nm$mem
}

# A data frame: its columns read as sas_work_add() reads them
# (prepare_work(), meta_from_columns()).
ide_view_df_source <- function(df, title) {
  d <- prepare_work(list(view = df))[[1]]
  m <- meta_list(meta_from_columns(d))
  list(cols = unname(as.list(d)), vars = ide_view_meta_vars(m), title = title, nobs = nrow(d))
}

# The adapter: View() (ide_view_call()) in an interactive session that is not
# rendering with knitr, the IDE features not turned off.  A failing call
# gives a warning; the display copy is returned all the same.
ide_view_open <- function(df, title) {
  if (isFALSE(ide_setting("sasonr.ide", "SASONR_IDE"))) {
    return(FALSE)
  }
  caps <- ide_caps()
  if (!isTRUE(caps$interactive) || isTRUE(caps$knitr)) {
    return(FALSE)
  }
  tryCatch(
    {
      ide_view_call(df, title)
      TRUE
    },
    error = function(e) {
      rlang::warn(
        paste0(
          "The IDE call for the data viewer failed: ",
          conditionMessage(e),
          "\nsas_view() returns the display copy."
        ),
        class = "sasonr_ide_warning",
        feature = "view"
      )
      FALSE
    }
  )
}

# View() as the console finds it past the global environment: RStudio and
# Positron put their data viewer on the search path ("tools:rstudio",
# "tools:positron") in front of utils::View(), which alone would open R's
# own data editor.  A View() of the user's workspace is passed over, and a
# View() that calls sas_view() again (a wrapper) is not followed: the inner
# call opens nothing (ide_env$viewing), so there is no endless recursion.
ide_view_call <- function(df, title) {
  if (isTRUE(ide_env$viewing)) {
    rlang::abort("View() calls sas_view() again; the viewer is not opened twice")
  }
  ide_env$viewing <- TRUE
  on.exit(ide_env$viewing <- FALSE, add = TRUE)
  view <- get("View", envir = parent.env(globalenv()), mode = "function")
  view(df, title)
}
