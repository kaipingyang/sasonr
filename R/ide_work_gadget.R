#' Add data frames to WORK from RStudio
#'
#' Before **Submit SAS file** or **Submit SAS selection** runs a program in
#' RStudio, it looks for the WORK data sets that the program reads but
#' neither creates first nor finds in the WORK library of `sasonr_session`
#' (SET, MERGE, UPDATE, MODIFY, DATA= of a procedure, FROM and JOIN of PROC
#' SQL, DATASET: of a hash object). When there are some, a dialog lists
#' them. Each one gets a source: a data frame of the global environment, a
#' data set of a package (such as `pharmaverseadam::adsl`), or any R
#' expression typed in the text field. A data frame with the same name is
#' chosen already. **Run** adds the data frames with [sas_work_add()] and
#' submits the program; **Cancel** submits nothing.
#'
#' The dialog shows the equivalent `sas_work_add()` call, and Run prints it
#' in the console, so the call can be copied into a script.
#'
#' Names built with macro variables or macro calls are not checked. After
#' a macro call, `%INCLUDE`, `CALL EXECUTE` or PROC DATASETS the rest of the
#' program is not checked either. Outside an interactive RStudio session, or
#' without the shiny and miniUI packages, there is no dialog and the
#' program runs as it is. Then a program that reads a missing data set gets
#' the error "File WORK.X.DATA does not exist." and, in the session of the
#' addins, a NOTE after it that shows the `sas_work_add()` call.
#'
#' The addin **Manage WORK data** (`sasonr_addin_work()`) opens the dialog
#' with the data sets in WORK, their size and the R expression they came
#' from. Each one can be kept, replaced by another data frame or removed,
#' and new ones can be added.
#'
#' @return `sasonr_addin_work()`: the session, invisibly; `NULL` when the
#'   dialog is cancelled.
#' @seealso [sasonr_addins], [sas_work_add()]
#' @name sasonr_work_dialog
NULL

#' @rdname sasonr_work_dialog
#' @export
sasonr_addin_work <- function() {
  if (!ide_work_gadget_ok()) {
    sasonr_abort(
      paste0(
        "Manage WORK data needs an interactive RStudio session and the packages shiny and miniUI;",
        " elsewhere use sas_work_add()."
      ),
      "sasonr_ide_unavailable"
    )
  }
  s <- ide_addin_session()
  members <- work_members(s)
  spec <- ide_work_gadget_api(
    members,
    ide_work_candidates(ide_addin_env()),
    info = ide_work_info(s, members),
    manage = TRUE
  )
  if (is.null(spec)) {
    return(invisible(NULL))
  }
  ide_work_apply(spec, s)
}

# The check before a submission: NULL to go on, FALSE when the user cancels.
ide_work_precheck <- function(code, s) {
  if (!ide_work_gadget_ok()) {
    return(NULL)
  }
  miss <- ide_work_missing(code, s)
  if (!length(miss)) {
    return(NULL)
  }
  spec <- ide_work_gadget_api(miss, ide_work_candidates(ide_addin_env()))
  if (is.null(spec)) {
    cli::cli_inform(
      c("i" = "Nothing submitted: the dialog was cancelled."),
      class = "sasonr_message"
    )
    return(FALSE)
  }
  ide_work_apply(spec, s)
  NULL
}

# Whether the dialog can open: an interactive RStudio session with shiny
# and miniUI.
ide_work_gadget_ok <- function(caps = ide_caps()) {
  isTRUE(caps$interactive) &&
    identical(caps$ide, "rstudio") &&
    !isTRUE(caps$knitr) &&
    pkg_installed("shiny") &&
    pkg_installed("miniUI")
}

# The sources offered: data frames of `env` (`name`), then the data sets of
# loaded packages and of pharmaverseadam / pharmaversesdtm when installed
# (`pkg::name`).  A named character vector: label -> R expression.
ide_work_candidates <- function(env = globalenv()) {
  nms <- ls(env)
  df <- vapply(
    nms,
    function(n) is.data.frame(get0(n, envir = env, inherits = FALSE)),
    logical(1)
  )
  glob <- nms[df]
  pkgs <- loadedNamespaces()
  extra <- c("pharmaverseadam", "pharmaversesdtm")
  extra <- extra[!extra %in% pkgs & nzchar(vapply(extra, function(p) system.file(package = p), ""))]
  for (p in extra) {
    if (requireNamespace(p, quietly = TRUE)) pkgs <- c(pkgs, p)
  }
  pk <- unlist(
    lapply(sort(unique(pkgs)), function(p) {
      lz <- tryCatch(ls(getNamespaceInfo(p, "lazydata")), error = function(e) character())
      if (length(lz)) paste0(p, "::", lz)
    }),
    use.names = FALSE
  )
  out <- c(glob, pk)
  stats::setNames(out, out)
}

# The source chosen first for `member`: the data frame of the same name,
# else a package data set of that name; "" when there is none.
ide_work_preselect <- function(member, cands) {
  base <- tolower(sub("^.*::", "", cands))
  hit <- cands[base == tolower(member)]
  if (length(hit)) hit[[1]] else ""
}

# "rows x cols; source" for each member.
ide_work_info <- function(s, members) {
  src <- s$ide_sources %||% list()
  vapply(
    members,
    function(m) {
      d <- get(m, envir = s$work)
      paste0(
        nrow(d),
        " \u00d7 ",
        ncol(d),
        if (!is.null(src[[m]])) paste0("; ", src[[m]])
      )
    },
    ""
  )
}

# The R code of a change: `spec` is list(add = named R expressions,
# remove = member names, attrs = NULL or "columns").
ide_work_code <- function(spec, session = "sasonr_session") {
  add <- spec$add[nzchar(spec$add)]
  out <- character()
  if (length(add)) {
    out <- c(
      out,
      paste0(
        "sas_work_add(",
        session,
        ", list(",
        paste0(r_name(tolower(names(add))), " = ", unname(add), collapse = ", "),
        ")",
        if (!is.null(spec$attrs)) paste0(", attrs = \"", spec$attrs, "\""),
        ")"
      )
    )
  }
  if (length(spec$remove)) {
    out <- c(
      out,
      paste0(
        "sas_run(\"proc datasets lib=work nolist; delete ",
        paste(toupper(spec$remove), collapse = " "),
        "; quit;\", session = ",
        session,
        ")"
      )
    )
  }
  out
}

# The data frames of the R expressions `add` (named), evaluated in `env`.
ide_work_eval <- function(add, env = ide_addin_env()) {
  add <- add[nzchar(add)]
  out <- lapply(names(add), function(m) {
    val <- tryCatch(
      eval(parse(text = add[[m]], keep.source = FALSE), envir = env),
      error = function(e) {
        sasonr_abort(
          paste0("WORK.", toupper(m), ": `", add[[m]], "` failed: ", conditionMessage(e)),
          "sasonr_addin"
        )
      }
    )
    if (!is.data.frame(val)) {
      sasonr_abort(
        paste0("WORK.", toupper(m), ": `", add[[m]], "` is not a data frame."),
        "sasonr_addin"
      )
    }
    val
  })
  stats::setNames(out, tolower(names(add)))
}

# Apply a change to session `s`: add or replace, remove; print the code.
ide_work_apply <- function(spec, s) {
  code <- ide_work_code(spec)
  if (!length(code)) {
    return(invisible(s))
  }
  work <- ide_work_eval(spec$add)
  cat(code, sep = "\n")
  if (length(work)) {
    sas_work_add(s, work, attrs = spec$attrs %||% "error")
    src <- s$ide_sources %||% list()
    add <- spec$add[nzchar(spec$add)]
    src[tolower(names(add))] <- as.list(unname(add))
    s$ide_sources <- src
  }
  if (length(spec$remove)) {
    sas_run(
      paste0(
        "proc datasets lib=work nolist; delete ",
        paste(spec$remove, collapse = " "),
        "; quit;"
      ),
      session = s
    )
    s$ide_sources[spec$remove] <- NULL
  }
  invisible(s)
}

# The dialog (a function of its own, so that tests can mock it).
ide_work_gadget_api <- function(members, cands, info = NULL, manage = FALSE) {
  ide_work_gadget(members, cands, info, manage)
}

# The shiny gadget: one row per member (its source: a choice and a text
# field for an R expression); with `manage`, also keep / remove and three
# rows for new members.  Returns the change (ide_work_code()) or NULL.
ide_work_gadget <- function(members, cands, info = NULL, manage = FALSE) {
  none <- if (manage) c("(keep)" = "", "(remove)" = ".remove") else c("(none)" = "")
  n_new <- if (manage) 3L else 0L
  row <- function(i) {
    m <- members[[i]]
    shiny::fluidRow(
      shiny::column(
        3,
        shiny::strong(paste0("WORK.", toupper(m))),
        if (!is.null(info)) shiny::div(shiny::tags$small(info[[i]]))
      ),
      shiny::column(
        5,
        shiny::selectInput(
          paste0("src", i),
          NULL,
          c(none, cands),
          selected = if (manage) "" else ide_work_preselect(m, cands),
          width = "100%"
        )
      ),
      shiny::column(
        4,
        shiny::textInput(
          paste0("expr", i),
          NULL,
          placeholder = "or an R expression",
          width = "100%"
        )
      )
    )
  }
  new_row <- function(j) {
    shiny::fluidRow(
      shiny::column(3, shiny::textInput(paste0("new", j), NULL, placeholder = "new name")),
      shiny::column(
        5,
        shiny::selectInput(paste0("newsrc", j), NULL, c("(none)" = "", cands), width = "100%")
      ),
      shiny::column(
        4,
        shiny::textInput(
          paste0("newexpr", j),
          NULL,
          placeholder = "or an R expression",
          width = "100%"
        )
      )
    )
  }
  ui <- miniUI::miniPage(
    miniUI::gadgetTitleBar(
      if (manage) "WORK data of sasonr_session" else "Data sets the program reads",
      left = miniUI::miniTitleBarCancelButton(),
      right = miniUI::miniTitleBarButton("done", if (manage) "Apply" else "Run", primary = TRUE)
    ),
    miniUI::miniContentPanel(
      shiny::p(
        if (manage) {
          "Keep, replace or remove each data set, or add new ones."
        } else {
          "These WORK data sets are read by the program but are not in WORK. Choose a data frame for each."
        }
      ),
      lapply(seq_along(members), row),
      if (n_new) shiny::h5("Add"),
      lapply(seq_len(n_new), new_row),
      shiny::h5("Equivalent code"),
      shiny::verbatimTextOutput("code")
    )
  )
  server <- function(input, output, session) {
    spec <- shiny::reactive({
      pick <- function(sel, txt) {
        txt <- trimws(txt %||% "")
        if (nzchar(txt)) txt else sel %||% ""
      }
      src <- vapply(
        seq_along(members),
        function(i) pick(input[[paste0("src", i)]], input[[paste0("expr", i)]]),
        ""
      )
      names(src) <- members
      new_nm <- vapply(seq_len(n_new), function(j) trimws(input[[paste0("new", j)]] %||% ""), "")
      new_src <- vapply(
        seq_len(n_new),
        function(j) pick(input[[paste0("newsrc", j)]], input[[paste0("newexpr", j)]]),
        ""
      )
      names(new_src) <- new_nm
      add <- c(src[nzchar(src) & src != ".remove"], new_src[nzchar(new_nm) & nzchar(new_src)])
      list(
        add = add,
        remove = members[src == ".remove"],
        attrs = if (manage) "columns"
      )
    })
    output$code <- shiny::renderText(paste(ide_work_code(spec()), collapse = "\n"))
    shiny::observeEvent(input$done, {
      sp <- spec()
      ok <- tryCatch(
        {
          ide_work_eval(sp$add)
          TRUE
        },
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error")
          FALSE
        }
      )
      if (ok) shiny::stopApp(sp)
    })
    shiny::observeEvent(input$cancel, shiny::stopApp(NULL))
  }
  shiny::runGadget(
    ui,
    server,
    viewer = shiny::dialogViewer("sasonr", width = 900, height = 600),
    stopOnCancel = FALSE
  )
}
