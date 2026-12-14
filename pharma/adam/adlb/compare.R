# Run pharma/adam/adsl/adsl.sas and then pharma/adam/adlb/adlb.sas with sasonr on the
# SDTM data sets of pharmaversesdtm and compare the resulting ADLB with the
# ADLB reference data set published by pharmaverse/pharmaverseadam.
#
# Usage (from the root of the sasonr repository):
#   Rscript pharma/adam/adlb/compare.R
#
# Needs the packages sasonr, pharmaversesdtm and pharmaverseadam.

library(sasonr)

read_program <- function(...) {
  paste(readLines(file.path("pharma", "adam", ...)), collapse = "\n")
}

# SDTM input: the data sets of pharmaversesdtm, as they come
sdtm <- list(
  dm = pharmaversesdtm::dm,
  ds = pharmaversesdtm::ds,
  ex = pharmaversesdtm::ex,
  ae = pharmaversesdtm::ae,
  lb = pharmaversesdtm::lb
)

# ADSL first, then ADLB in the same session (ADLB reads WORK.ADSL)
session <- sas_session()
for (program in c("adsl/adsl.sas", "adlb/adlb.sas")) {
  time <- system.time(
    res <- sas_run(read_program(program), work = sdtm, session = session)
  )
  cat(program, "ran in", round(time[["elapsed"]], 1), "seconds\n")
  if (res$status != "ok") {
    cat(res$errors, sep = "\n")
    stop(program, " ended with an ERROR")
  }
  sdtm <- list()
}

work <- res$work
names(work) <- tolower(names(work))
got <- work$adlb
names(got) <- toupper(names(got))

ref <- pharmaverseadam::adlb

# Variable labels of the result
labels <- sas_meta(session)$adlb$labels
names(labels) <- toupper(names(labels))
sas_session_close(session)

# Values on a common scale: SAS has no character missing value (a blank is
# missing), dates are days since 1960-01-01 and datetimes seconds since
# 1960-01-01 00:00:00.
sas_epoch_days <- as.numeric(as.Date("1960-01-01"))
sas_epoch_secs <- as.numeric(as.POSIXct("1960-01-01", tz = "UTC"))

to_common <- function(x) {
  if (inherits(x, "POSIXct")) {
    return(as.numeric(x) - sas_epoch_secs)
  }
  if (inherits(x, "Date")) {
    return(as.numeric(x) - sas_epoch_days)
  }
  if (is.character(x) || is.factor(x)) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    return(sub(" +$", "", x))
  }
  as.numeric(x)
}

kind <- function(x) {
  if (is.character(x) || is.factor(x)) "character" else "numeric"
}

# Rows: matched on the keys STUDYID, USUBJID and ASEQ
key_ref <- paste(ref$STUDYID, ref$USUBJID, ref$ASEQ)
key_got <- paste(got$STUDYID, got$USUBJID, got$ASEQ)
stopifnot(!anyDuplicated(key_ref), !anyDuplicated(key_got))
rows_ref_only <- setdiff(key_ref, key_got)
rows_got_only <- setdiff(key_got, key_ref)
got <- got[match(key_ref, key_got), , drop = FALSE]

cols_ref_only <- setdiff(names(ref), names(got))
cols_got_only <- setdiff(names(got), names(ref))
common <- intersect(names(ref), names(got))

report <- lapply(common, function(v) {
  r <- ref[[v]]
  g <- got[[v]]
  same_kind <- kind(r) == kind(g)
  if (same_kind) {
    rc <- to_common(r)
    gc <- to_common(g)
    diff <- if (is.character(rc)) {
      rc != gc
    } else {
      !((is.na(rc) & is.na(gc)) | (!is.na(rc) & !is.na(gc) & rc == gc))
    }
    diff[is.na(diff)] <- TRUE
  } else {
    diff <- rep(TRUE, length(r))
  }
  example <- if (any(diff)) {
    i <- which(diff)[1]
    sprintf(
      "%s: ref=%s sasonr=%s",
      key_ref[i],
      format(r[i]),
      format(g[i])
    )
  } else {
    ""
  }
  data.frame(
    column = v,
    type_ref = kind(r),
    type_sasonr = kind(g),
    label_ref = attr(r, "label", exact = TRUE) %||% "",
    label_sasonr = labels[[v]] %||% "",
    n_diff = sum(diff),
    example = example
  )
})
report <- do.call(rbind, report)

cat("Reference: pharmaverseadam", format(packageVersion("pharmaverseadam")))
cat(", SDTM: pharmaversesdtm", format(packageVersion("pharmaversesdtm")))
cat(", sasonr", format(packageVersion("sasonr")), "\n")
cat("Rows: reference", nrow(ref), "/ sasonr", nrow(work$adlb), "\n")
if (length(rows_ref_only)) {
  cat("Rows only in the reference:", rows_ref_only, "\n")
}
if (length(rows_got_only)) {
  cat("Rows only in the sasonr result:", rows_got_only, "\n")
}
if (length(cols_ref_only)) {
  cat("Columns only in the reference:", cols_ref_only, "\n")
}
if (length(cols_got_only)) {
  cat("Columns only in the sasonr result:", cols_got_only, "\n")
}
matched <- report$n_diff == 0 & report$type_ref == report$type_sasonr
cat(
  "Columns matched (values and types):",
  sum(matched),
  "/",
  length(names(ref)),
  "\n"
)
cat("Column order the same:", identical(names(ref), names(work$adlb) |> toupper()), "\n\n")
if (any(!matched)) {
  print(
    report[!matched, c("column", "type_ref", "type_sasonr", "n_diff", "example")],
    row.names = FALSE
  )
}
lab_diff <- report$label_ref != report$label_sasonr
cat("\nLabels differing:", sum(lab_diff), "\n")
if (any(lab_diff)) {
  print(report[lab_diff, c("column", "label_ref", "label_sasonr")], row.names = FALSE)
}
