# The match-merge plan as it was built before the vectorised version: one
# loop over the BY groups.  Kept as the reference of the differential tests in
# test-merge-plan.R.  Returns the plan and whether the repeats NOTE is due.
merge_plan_loop <- function(dfs, by, descending = rep(FALSE, length(by))) {
  for (df in dfs) {
    sas_rt_check_sorted(df, by, descending)
  }
  keys <- dplyr::bind_rows(lapply(seq_along(dfs), function(j) {
    k <- dfs[[j]][by]
    k$.src <- rep(j, nrow(k))
    k$.row <- seq_len(nrow(k))
    k
  }))
  keys <- keys[sas_order(keys, c(by, ".src", ".row"), c(descending, FALSE, FALSE)), ]
  grp <- cumsum(rlang::exec(key_change, !!!unname(as.list(keys[by]))))
  plan <- list()
  rep_same_group <- FALSE
  for (g in unique(grp)) {
    sub <- keys[grp == g, ]
    rows_by_src <- lapply(seq_along(dfs), function(j) sub$.row[sub$.src == j])
    if (sum(lengths(rows_by_src) > 1L) > 1L) {
      rep_same_group <- TRUE
    }
    m <- max(lengths(rows_by_src))
    for (r in seq_len(m)) {
      idx <- vapply(
        rows_by_src,
        function(x) if (r <= length(x)) x[r] else NA_integer_,
        integer(1)
      )
      plan[[length(plan) + 1L]] <- c(
        list(.new = r == 1L),
        stats::setNames(as.list(idx), paste0(".r", seq_along(dfs))),
        stats::setNames(
          lapply(rows_by_src, function(x) as.numeric(length(x) > 0)),
          paste0(".in", seq_along(dfs))
        ),
        as.list(sub[1, by])
      )
    }
  }
  plan <- dplyr::bind_rows(plan)
  # no observations in any data set: a plan without rows (the loop itself
  # made a plan without columns)
  if (!nrow(keys)) {
    plan <- c(
      list(.new = logical()),
      stats::setNames(
        rep(list(integer()), length(dfs)),
        paste0(".r", seq_along(dfs))
      ),
      stats::setNames(
        rep(list(numeric()), length(dfs)),
        paste0(".in", seq_along(dfs))
      ),
      lapply(as.list(keys[by]), `[`, 0L)
    )
    plan <- tibble::as_tibble(plan)
  }
  for (k in seq_along(by)) {
    keyset <- unname(as.list(plan[by[seq_len(k)]]))
    plan[[paste0("first.", by[k])]] <- rlang::exec(sas_by_first, !!!keyset)
    plan[[paste0("last.", by[k])]] <- rlang::exec(sas_by_last, !!!keyset)
  }
  list(plan = plan, repeats = rep_same_group)
}
