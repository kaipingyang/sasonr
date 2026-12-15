# Build the adverse event table of pharma/tfl/t_ae_soc_pt the pharmaverse
# way, from the same ADSL and ADAE reference data sets published by
# pharmaverse/pharmaverseadam, so that the output of t_ae_soc_pt.sas
# (output/t_ae_soc_pt.lst and .rtf, written by make_output.R) can be read
# next to these tables:
#
# - tern + rtables, following the AET02 layout of the TLG Catalog
#   (output/t_ae_soc_pt_tern.txt and .rtf);
# - gtsummary, tbl_hierarchical() (output/t_ae_soc_pt_gtsummary.html and
#   .rtf).
#
# Then every cell of both tables (n and the displayed percentage) is checked
# against the cards reference (cards_reference.R), with the percentage
# rounded half away from zero to one decimal, the rule of the SAS program.
#
# The cells are written differently: the SAS program writes `n (xx.x)`
# (n in 3 columns, the percentage in 5), tern writes `xx (xx.x%)` and a zero
# count as `0`, gtsummary writes `n (x.x%)` and a zero count as `0 (0.0%)`.
# The lines are in alphabetical order in all three tables (the TLG Catalog
# sorts AET02 by decreasing frequency; that step is left out here).
#
# Usage (from the root of the sasonr repository):
#   Rscript pharma/tfl/t_ae_soc_pt/reference_tables.R
#
# Needs the packages cards, dplyr, tidyr, tern, rtables, gtsummary, gt,
# r2rtf and pharmaverseadam.

suppressPackageStartupMessages({
  library(dplyr, warn.conflicts = FALSE)
  library(rtables)
  library(tern)
  library(gtsummary)
})

dir <- file.path("pharma", "tfl", "t_ae_soc_pt")
out <- file.path(dir, "output")
dir.create(out, showWarnings = FALSE)

arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")

adsl <- pharmaverseadam::adsl |>
  filter(SAFFL == "Y") |>
  mutate(TRT01A = factor(TRT01A, levels = arms))

# Treatment-emergent events of the safety population; system organ class
# and preferred term as factors in alphabetical order
adae <- pharmaverseadam::adae |>
  filter(TRTEMFL == "Y") |>
  select(USUBJID, AEBODSYS, AEDECOD) |>
  inner_join(select(adsl, USUBJID, TRT01A), by = "USUBJID") |>
  mutate(
    AEBODSYS = factor(AEBODSYS, levels = sort(unique(AEBODSYS))),
    AEDECOD = factor(AEDECOD, levels = sort(unique(AEDECOD)))
  )
formatters::var_labels(adae)[c("AEBODSYS", "AEDECOD")] <- c(
  "System Organ Class",
  "Preferred Term"
)

title <- "Subjects with Treatment-Emergent Adverse Events by System Organ Class and Preferred Term"

# tern + rtables: AET02 ---------------------------------------------------------

aet02 <- function(round_type = "iec") {
  lyt <- basic_table(
    title = "Table 14.3.1.1",
    subtitles = c(title, "Safety Population"),
    main_footer = "Percentages are based on the number of subjects in the safety population (N).",
    show_colcounts = TRUE,
    round_type = round_type
  ) |>
    split_cols_by("TRT01A") |>
    add_overall_col("Total") |>
    analyze_num_patients(
      vars = "USUBJID",
      .stats = c("unique", "nonunique"),
      .labels = c(
        unique = "Total number of patients with at least one adverse event",
        nonunique = "Overall total number of events"
      )
    ) |>
    split_rows_by(
      "AEBODSYS",
      child_labels = "visible",
      nested = FALSE,
      split_fun = drop_split_levels,
      label_pos = "topleft",
      split_label = formatters::obj_label(adae$AEBODSYS)
    ) |>
    summarize_num_patients(
      var = "USUBJID",
      .stats = c("unique", "nonunique"),
      .labels = c(
        unique = "Total number of patients with at least one adverse event",
        nonunique = "Total number of events"
      )
    ) |>
    count_occurrences(
      vars = "AEDECOD",
      .indent_mods = -1L,
      # the default format of this statistic is a function that rounds on
      # its own; a format string follows round_type
      .formats = if (round_type == "sas") c(count_fraction_fixed_dp = "xx (xx.x%)")
    ) |>
    append_varlabels(adae, "AEDECOD", indent = 1L)
  build_table(lyt, df = adae, alt_counts_df = adsl) |>
    prune_table()
}

tbl_tern <- aet02()
formatters::export_as_txt(
  tbl_tern,
  file = file.path(out, "t_ae_soc_pt_tern.txt"),
  paginate = FALSE
)
formatters::export_as_rtf(
  tbl_tern,
  file = file.path(out, "t_ae_soc_pt_tern.rtf"),
  landscape = TRUE
)

# gtsummary: tbl_hierarchical() -------------------------------------------------

tbl_gts <- tbl_hierarchical(
  data = adae,
  variables = c(AEBODSYS, AEDECOD),
  by = TRT01A,
  id = USUBJID,
  denominator = adsl,
  overall_row = TRUE,
  label = list(
    ..ard_hierarchical_overall.. = "Subjects with at least one TEAE",
    AEBODSYS = "System Organ Class",
    AEDECOD = "Preferred Term"
  ),
  # one decimal for every percentage (label_style_percent() gives small
  # percentages one more decimal)
  digits = everything() ~ list(p = label_style_number(digits = 1, scale = 100))
) |>
  add_overall(last = TRUE, col_label = "**Total**  \nN = {N}") |>
  modify_caption(paste("**Table 14.3.1.1**", title, "Safety Population", sep = "  \n"))

gt_tbl <- as_gt(tbl_gts)
gt::gtsave(gt_tbl, file.path(out, "t_ae_soc_pt_gtsummary.html"))
gt::gtsave(gt_tbl, file.path(out, "t_ae_soc_pt_gtsummary.rtf"))

# Check both tables against the cards reference --------------------------------

source(file.path(dir, "cards_reference.R"))
ref <- cards_reference(pharmaverseadam::adsl, pharmaverseadam::adae)
expected <- ref$expected |>
  mutate(pct_exp = if_else(n > 0, floor(pct * 10 + 0.5) / 10, NA_real_)) |>
  select(level, AEBODSYS, AEDECOD, trtn, n_exp = n, pct_exp)

# "12 (14.0%)", "12 (14%)", "0" or "0 (0%)" -> n and percentage
parse_cell <- function(x) {
  tibble(
    n = as.integer(sub("^ *([0-9]+).*$", "\\1", x)),
    pct = suppressWarnings(as.numeric(sub("^.*\\( *([0-9.]+)%\\)$", "\\1", x)))
  )
}

# tern: the subject-count rows of the table (labels, event counts left out)
tern_cells <- function(tbl) {
  rows <- make_row_df(tbl)
  cells <- get_formatted_cells(tbl)
  path <- rows$path
  at <- function(i) vapply(path, \(p) if (length(p) >= i) p[[i]] else "", "")
  lines <- tibble(
    row = seq_along(path),
    node = rows$node_class,
    p2 = at(2),
    p3 = at(3),
    p4 = at(4),
    p5 = at(5)
  ) |>
    mutate(
      level = case_when(
        p2 == "USUBJID" & p3 == "Total number of patients with at least one adverse event" ~ 0,
        p4 == "@content" & p5 == "Total number of patients with at least one adverse event" ~ 1,
        p4 == "AEDECOD" ~ 2
      ),
      AEBODSYS = if_else(level == 0, "", p3),
      AEDECOD = if_else(level == 2, p5, "")
    ) |>
    filter(!is.na(level))
  bind_rows(lapply(1:4, function(k) {
    bind_cols(
      select(lines, level, AEBODSYS, AEDECOD),
      trtn = k,
      cell = cells[lines$row, k],
      parse_cell(cells[lines$row, k])
    )
  }))
}

gts_cells <- function(tbl) {
  body <- tbl$table_body |>
    mutate(
      level = match(variable, c("..ard_hierarchical_overall..", "AEBODSYS", "AEDECOD")) - 1,
      AEBODSYS = case_when(level == 1 ~ label, level == 2 ~ group1_level, .default = ""),
      AEDECOD = if_else(level == 2, label, "")
    )
  stats <- c("stat_1", "stat_2", "stat_3", "stat_0")
  bind_rows(lapply(1:4, function(k) {
    bind_cols(
      select(body, level, AEBODSYS, AEDECOD),
      trtn = k,
      cell = body[[stats[k]]],
      parse_cell(body[[stats[k]]])
    )
  }))
}

check <- function(name, cells) {
  cmp <- full_join(cells, expected, by = c("level", "AEBODSYS", "AEDECOD", "trtn")) |>
    mutate(
      n = coalesce(n, 0L),
      n_exp = coalesce(n_exp, 0L),
      line_missing = is.na(cell),
      n_diff = n != n_exp,
      pct_diff = n_exp > 0 & !n_diff & (is.na(pct) | abs(pct - pct_exp) > 1e-9)
    )
  cat(name, "\n")
  cat("  cells compared:          ", nrow(cmp), "\n")
  cat("  lines missing:           ", sum(cmp$line_missing), "\n")
  cat("  n differing:             ", sum(cmp$n_diff), "\n")
  cat("  % differing (displayed): ", sum(cmp$pct_diff), "\n")
  bad <- filter(cmp, line_missing | n_diff | pct_diff)
  if (nrow(bad)) {
    bad <- mutate(
      bad,
      column = c(arms, "Total")[trtn],
      n_over_N = n_exp / ref$big_n$bign[trtn] * 100
    )
    print(
      as.data.frame(head(
        bad[, c("AEBODSYS", "AEDECOD", "column", "cell", "n_over_N", "pct_exp")],
        20
      )),
      row.names = FALSE
    )
  }
  invisible(cmp)
}

cat("Data: pharmaverseadam", format(packageVersion("pharmaverseadam")))
cat(", cards", format(packageVersion("cards")))
cat(", tern", format(packageVersion("tern")))
cat(", rtables", format(packageVersion("rtables")))
cat(", gtsummary", format(packageVersion("gtsummary")), "\n\n")

check("tern + rtables (AET02, default rounding)", tern_cells(tbl_tern))
# round_type = "sas" rounds half away from zero; tern's own format function
# of count_occurrences() is replaced by a format string so that it applies
check(
  "tern + rtables (AET02, round_type = \"sas\", format string for the terms)",
  tern_cells(aet02("sas"))
)
check("gtsummary (tbl_hierarchical)", gts_cells(tbl_gts))

cat(
  "\nWritten:",
  file.path(
    out,
    c(
      "t_ae_soc_pt_tern.txt",
      "t_ae_soc_pt_tern.rtf",
      "t_ae_soc_pt_gtsummary.html",
      "t_ae_soc_pt_gtsummary.rtf"
    )
  ),
  sep = "\n  "
)
