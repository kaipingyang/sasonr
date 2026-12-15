# Write the output of pharma/tfl/t_ae_soc_pt/t_ae_soc_pt.sas with sasonr:
# the listing (output/t_ae_soc_pt.lst) and the table in ODS RTF
# (output/t_ae_soc_pt.rtf). The program runs as it is, between an
# ODS RTF FILE= statement and ODS RTF CLOSE.
#
# When the program stops on a feature that sasonr does not run yet, the
# script runs t_ae_soc_pt_fallback.sas instead and says so; when that one
# cannot write the table in ODS RTF either, only its listing is written.
#
# Usage (from the root of the sasonr repository):
#   Rscript pharma/tfl/t_ae_soc_pt/make_output.R
#
# Needs the packages sasonr and pharmaverseadam.

library(sasonr)

dir <- file.path("pharma", "tfl", "t_ae_soc_pt")
out <- file.path(dir, "output")
dir.create(out, showWarnings = FALSE)
rtf <- file.path(out, "t_ae_soc_pt.rtf")

input <- list(adsl = pharmaverseadam::adsl, adae = pharmaverseadam::adae)

run_program <- function(file, with_rtf = TRUE) {
  code <- paste(readLines(file.path(dir, file)), collapse = "\n")
  if (with_rtf) {
    code <- paste0("ods rtf file=\"", rtf, "\";\n", code, "\nods rtf close;\n")
  }
  res <- tryCatch(
    sas_run(code, work = input),
    sasonr_unsupported = function(e) e
  )
  if (inherits(res, "condition")) {
    cat(file, "stopped:", conditionMessage(res), "\n")
    unlink(rtf)
    return(NULL)
  }
  if (res$status != "ok") {
    cat(res$errors, sep = "\n")
    stop(file, " ended with an ERROR")
  }
  cat("Program run:", file, if (with_rtf) "(listing and ODS RTF)" else "(listing)", "\n")
  res
}

unlink(rtf)
res <- run_program("t_ae_soc_pt.sas")
if (is.null(res)) {
  res <- run_program("t_ae_soc_pt_fallback.sas")
}
if (is.null(res)) {
  res <- run_program("t_ae_soc_pt_fallback.sas", with_rtf = FALSE)
}
stopifnot(!is.null(res))
lst <- res$listing
if (!file.exists(rtf)) {
  # the fallback program sets no PAGESIZE=: its page has no length limit and
  # its footnotes come after a long run of blank lines, written here as one
  blank <- !nzchar(trimws(lst))
  lst <- lst[!(blank & c(FALSE, utils::head(blank, -1L)))]
}
writeLines(lst, file.path(out, "t_ae_soc_pt.lst"))
cat("Written:", file.path(out, "t_ae_soc_pt.lst"), if (file.exists(rtf)) rtf, sep = "\n  ")
