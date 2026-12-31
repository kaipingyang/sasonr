# Export WORK data sets as CSV files in the PROC EXPORT (DBMS=CSV) layout,
# plus a table of variable attributes shaped like DICTIONARY.COLUMNS.

csv_field <- function(x) {
  x[is.na(x)] <- ""
  q <- grepl("[,\"\n]", x, perl = TRUE)
  x[q] <- paste0("\"", gsub("\"", "\"\"", x[q], fixed = TRUE), "\"")
  x
}

fmt_attr_text <- function(f) {
  if (is.null(f)) {
    return("")
  }
  toupper(f$text)
}

# Values of one column as PROC EXPORT writes them: formatted values for
# variables with a format, BEST12. for other numbers, blank for missing.
export_values <- function(x, fmt) {
  if (is.character(x)) {
    out <- if (is.null(fmt)) x else sas_fmt_apply(x, fmt)
    return(chr_rtrim(sub("^ +", "", out)))
  }
  out <- trimws(sas_fmt_apply(x, fmt))
  out[is.na(x) & out == "."] <- ""
  out
}

#' Write WORK data sets as CSV files with an attribute table
#'
#' Writes `<MEMNAME>.csv` for each data set of a [sas_run()] result (column
#' names as stored, formatted values, blank missing values) and `__attr.csv`
#' with columns memname, varnum, name, type, length, format, informat, label.
#' @param res A `sasonr_result`.
#' @param dir Output directory (created if needed).
#' @param values Write the `<MEMNAME>.csv` value files (`FALSE`: only the
#'   attribute table).
#' @examples
#' res <- sas_run("data a; x = 1.5; y = 'b'; run;")
#' out <- file.path(tempdir(), "work_csv")
#' sas_export_work(res, out)
#' readLines(file.path(out, "A.csv"))
#' @export
sas_export_work <- function(res, dir, values = TRUE) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  attr_rows <- list()
  for (nm in names(res$work)) {
    d <- res$work[[nm]]
    m0 <- res$meta[[nm]]
    if (is.null(m0)) {
      rlang::abort(
        paste0("sas_export_work(): WORK.", toupper(nm), " has no metadata"),
        class = "sasonr_internal_error"
      )
    }
    # (the result metadata still has the old shape at this boundary; a
    # variable without a length is an internal error, as before)
    if (is.list(m0) && length(m0$vars)) {
      bad_len <- Filter(
        function(v) is.null(m0$len[[v]]) || is.na(m0$len[[v]]),
        m0$vars
      )
      if (length(bad_len)) {
        rlang::abort(
          paste0(
            "sas_export_work(): variable ",
            bad_len[[1]],
            " of WORK.",
            toupper(nm),
            " has no length"
          ),
          class = "sasonr_internal_error"
        )
      }
    }
    m <- meta_descriptor(m0)
    # the columns are named in display case; the metadata is keyed by variable
    vars <- m@names[match(tolower(names(d)), m@names)]
    if (anyNA(vars)) {
      rlang::abort(
        paste0(
          "sas_export_work(): the columns of WORK.",
          toupper(nm),
          " do not match its metadata"
        ),
        class = "sasonr_internal_error"
      )
    }
    names(d) <- vars
    disp <- m@disp[match(vars, m@names)]
    if (values) {
      cols <- lapply(
        vars,
        function(v) csv_field(export_values(d[[v]], m@formats[[match(v, m@names)]]))
      )
      lines <- csv_field(disp)
      lines <- paste(lines, collapse = ",")
      if (nrow(d) > 0 && length(vars) > 0) {
        lines <- c(lines, rlang::exec(paste, !!!unname(cols), sep = ","))
      }
      # PROC EXPORT writes records of at most LRECL=32767 bytes; longer ones are cut
      long <- nchar(lines, type = "bytes") > 32767L
      if (any(long)) {
        lines[long] <- vapply(lines[long], function(l) rawToChar(charToRaw(l)[1:32767]), "")
      }
      writeLines(lines, file.path(dir, paste0(toupper(nm), ".csv")), useBytes = TRUE)
    }
    for (k in seq_along(vars)) {
      v <- vars[k]
      char <- is.character(d[[v]])
      len <- m@lengths[[match(v, m@names)]]
      attr_rows[[length(attr_rows) + 1L]] <- c(
        toupper(nm),
        k,
        disp[[k]],
        if (char) "char" else "num",
        len,
        fmt_attr_text(m@formats[[match(v, m@names)]]),
        fmt_attr_text(m@informats[[match(v, m@names)]]),
        m@labels[[match(v, m@names)]] %||% ""
      )
    }
  }
  hdr <- "memname,varnum,name,type,length,format,informat,label"
  body <- vapply(attr_rows, function(r) paste(csv_field(r), collapse = ","), "")
  writeLines(c(hdr, body), file.path(dir, "__attr.csv"), useBytes = TRUE)
  if (length(res$unordered) > 0) {
    writeLines(toupper(res$unordered), file.path(dir, "__unordered.txt"))
  }
  invisible(dir)
}
