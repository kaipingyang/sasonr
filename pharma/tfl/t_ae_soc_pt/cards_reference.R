# The reference for pharma/tfl/t_ae_soc_pt: subject counts computed with
# the cards package, sourced by compare.R and reference_tables.R.
#
# cards builds an analysis results data set (ARD): one row per statistic.
# ard_stack_hierarchical() counts subjects (id = USUBJID) for the any-event
# line, per system organ class and per preferred term within its class, for
# each actual treatment and (overall = TRUE) for all treatments together,
# with the safety population as the denominator. The caller attaches dplyr.
#
# cards_reference() returns a list:
# - big_n: one row per column of the table (trtn 1-4: Placebo, Xanomeline
#   Low Dose, Xanomeline High Dose, Total) with the big N (bign);
# - expected: one row per line of the table and column, with level (0 any
#   event, 1 system organ class, 2 preferred term), AEBODSYS, AEDECOD
#   ("" where they do not apply), n, bign and pct (n / bign * 100).

cards_reference <- function(adsl, adae) {
  saf <- adsl |>
    filter(SAFFL == "Y") |>
    select(USUBJID, TRT01A)

  teae <- adae |>
    filter(TRTEMFL == "Y") |>
    select(USUBJID, AEBODSYS, AEDECOD) |>
    inner_join(saf, by = "USUBJID")

  ard <- cards::ard_stack_hierarchical(
    data = teae,
    variables = c(AEBODSYS, AEDECOD),
    by = TRT01A,
    denominator = saf,
    id = USUBJID,
    over_variables = TRUE,
    overall = TRUE
  )

  # The ARD as a flat table: one row per line of the table and column
  arms <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose", "Total")
  level_of <- function(x) {
    vapply(x, \(v) if (is.null(v)) NA_character_ else as.character(v), "")
  }
  flat <- tibble(
    group1 = ard$group1,
    group1_level = level_of(ard$group1_level),
    group2_level = level_of(ard$group2_level),
    variable = ard$variable,
    variable_level = level_of(ard$variable_level),
    stat_name = ard$stat_name,
    stat = vapply(ard$stat, as.numeric, 0)
  )

  # Big N: the tabulation of the denominator, and its total
  big_n <- flat |>
    filter(variable == "TRT01A", stat_name == "n") |>
    transmute(trtn = match(variable_level, arms), bign = as.integer(stat))
  total_n <- flat |>
    filter(variable == "..ard_hierarchical_overall..", is.na(group1), stat_name == "N")
  big_n <- bind_rows(big_n, tibble(trtn = 4L, bign = as.integer(total_n$stat[1]))) |>
    arrange(trtn)

  expected <- flat |>
    filter(variable != "TRT01A", stat_name %in% c("n", "N")) |>
    mutate(
      by_arm = group1 %in% "TRT01A",
      trtn = if_else(by_arm, match(group1_level, arms), 4L),
      level = match(variable, c("..ard_hierarchical_overall..", "AEBODSYS", "AEDECOD")) - 1,
      AEBODSYS = case_when(
        level == 1 ~ variable_level,
        level == 2 & by_arm ~ group2_level,
        level == 2 ~ group1_level,
        .default = ""
      ),
      AEDECOD = if_else(level == 2, variable_level, "")
    ) |>
    select(trtn, level, AEBODSYS, AEDECOD, stat_name, stat) |>
    tidyr::pivot_wider(names_from = stat_name, values_from = stat) |>
    mutate(n = as.integer(n), bign = as.integer(N), pct = n / bign * 100) |>
    # the table has a line for every class and term with at least one subject
    filter(any(n > 0), .by = c(level, AEBODSYS, AEDECOD))

  list(big_n = big_n, expected = expected, ard = ard)
}
