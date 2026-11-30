# The WORK data sets of a sas_run() result with the column names sas_work()
# gives (the display case of the metadata).
work_disp <- function(res) {
  out <- res$work
  for (nm in names(out)) {
    names(out[[nm]]) <- vapply(names(out[[nm]]), function(v) res$meta[[nm]]$disp[[v]], "", USE.NAMES = FALSE)
  }
  out
}
