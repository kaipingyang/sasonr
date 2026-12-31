# ODS tables as R objects: print() of a list
# of tables.  A procedure on a data frame is its procedure form,
# sas_proc_<name>() (proc_form.R; PROC SORT: script.R).

#' @export
print.sasonr_ods_list <- function(x, ...) {
  cat("<sasonr_ods_list> ", length(x), " tables\n", sep = "")
  for (tb in x) {
    print(tb)
  }
  invisible(x)
}
