# ODS tables as R objects: print() of a list
# of tables and print() of the ODS OUTPUT data sets of a procedure result
# (`res@ods`).  A procedure on a data frame is its procedure form,
# sas_proc_<name>() (proc_form.R; PROC SORT: script.R).

#' @export
print.sasonr_ods_list <- function(x, ...) {
  cat("<sasonr_ods_list> ", length(x), " tables\n", sep = "")
  for (tb in x) {
    print(tb)
  }
  invisible(x)
}

#' @export
print.sasonr_ods_data <- function(x, ...) {
  for (nm in names(x)) {
    cat("$", nm, "\n", sep = "")
    print(x[[nm]], ...)
    cat("\n")
  }
  invisible(x)
}
