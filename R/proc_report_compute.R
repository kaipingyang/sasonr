# PROC REPORT R1: the computation (spec 14 R1 section 2, steps 2-6).
#
# report_compute() returns one `sasonr_ods_table` "Report" whose attribute
# "report" holds the report rows in output order: one row per detail row,
# summary row of a BREAK or RBREAK, rule line and blank (SKIP) line, with
# the text of every item.  Each step works on whole vectors: one stable
# radix order over the keys, one call of the MEANS kernel per analysis item
# and consolidation level, one order to place the break rows.

report_means_sp <- list(
  vardef = "df",
  alpha = 0.05,
  qntldef = 5L,
  two_sided = FALSE,
  weight = NULL,
  freq = NULL,
  exclnpwgt = FALSE
)

# The statistic `stat` of `x` in each cell (`gid` 1..G, non-decreasing,
# values held cell after cell): the MEANS kernel, its `bad` cells by the
# one-cell path.
report_cell_stats <- function(x, gid, G, stat) {
  s <- means_grouped_stats(x, gid, G, NULL, stat, report_means_sp)
  v <- s$value[, stat]
  if (any(s$bad)) {
    starts <- match(seq_len(G), gid)
    ends <- c(starts[-1L] - 1L, length(x))
    for (g in which(s$bad)) {
      xi <- x[starts[g]:ends[g]]
      v[g] <- means_cell_stats(xi, rep(1, length(xi)), NULL, stat, report_means_sp, FALSE)[[stat]]
    }
  }
  v
}

# The text of the values `x` of item `it` (not padded): the format of the
# item, BEST9. for an unformatted number.
report_value_text <- function(x, it) {
  if (it$char) {
    t <- if (is.null(it$fmt)) x else sas_fmt_apply(x, it$fmt)
    return(chr_rtrim(t))
  }
  t <- if (is.null(it$fmt)) sas_fmt_apply(x, 9L) else sas_fmt_apply(x, it$fmt)
  if (identical(it$just, "l")) {
    # LEFT places the formatted value (with the blanks its format writes)
    if (any(nchar(t) != it$width)) {
      abort_unsupported(
        "LEFT on a numeric PROC REPORT item narrower or wider than its format",
        it$line
      )
    }
    return(chr_rtrim(t))
  }
  if (identical(it$just, "c")) {
    # CENTER centres the whole formatted value, with the blanks its format
    # writes on either side
    return(t)
  }
  # a formatted value keeps the blanks its format writes on the right (a
  # missing value of a w.d format sits in the decimal point column)
  if (is.null(it$fmt)) trimws(t) else sub("^ +", "", t)
}

# The sort key of an ORDER / GROUP item over the rows: integer ranks of its
# formatted values (`text`), by ORDER= and DESCENDING.
report_item_rank <- function(x, text, it) {
  u <- unique(text)
  first <- match(u, text)
  key <- switch(
    it$order,
    formatted = {
      k <- if (it$char) {
        if (is.null(it$fmt)) chr_rtrim(x) else sas_fmt_apply(x, it$fmt)
      } else if (is.null(it$fmt)) {
        # an unformatted number is ordered by its BEST12. text
        sas_fmt_apply(x, 12L)
      } else {
        sas_fmt_apply(x, it$fmt)
      }
      ku <- k[first]
      if (anyDuplicated(ku) || length(unique(k)) != length(u)) {
        abort_unsupported(
          "PROC REPORT ORDER/GROUP values whose ordering text and printed text differ in grouping",
          it$line
        )
      }
      match(ku, sort(ku, method = "radix"))
    },
    internal = {
      # numbers: the missing values first (._ < . < .A < ... < .Z), then the
      # values; the missing value codes tell .A-.Z and ._ apart
      code <- if (it$char) NULL else sas_miss_code(x)
      key <- if (it$char) x else data.frame(code = code, x = x)
      if (vctrs::vec_unique_count(key) != length(u)) {
        abort_unsupported(
          "ORDER=INTERNAL with several internal values of one formatted value",
          it$line
        )
      }
      if (it$char) {
        xu <- x[first]
        match(xu, sort(xu, method = "radix"))
      } else {
        cu <- code[first]
        o <- order(is.na(cu), cu, x[first], method = "radix")
        match(seq_along(u), o)
      }
    },
    data = seq_along(u),
    freq = {
      n <- tabulate(match(text, u), length(u))
      by_data <- order(n, seq_along(u), method = "radix")
      by_fmt <- order(n, u, method = "radix")
      if (!identical(by_data, by_fmt)) {
        abort_unsupported("ORDER=FREQ with tied frequencies", it$line)
      }
      match(seq_along(u), by_data)
    }
  )
  if (it$descending) {
    key <- -key
  }
  key[match(text, u)]
}

report_compute <- function(df, spec, settings) {
  items <- spec$items
  line <- spec$line
  center <- if (is.na(spec$center)) isTRUE(settings@center) else spec$center
  if (center) {
    abort_unsupported("PROC REPORT under CENTER (its placement is not implemented)", line)
  }
  usage <- vapply(items, `[[`, "", "usage")
  keyed <- which(usage %in% c("order", "group"))
  # rows with a missing ORDER / GROUP value (blank, or any of ., .A-.Z, ._)
  # are left out unless MISSING
  keep <- rep(TRUE, nrow(df))
  for (j in keyed) {
    if (!items[[j]]$missing) {
      keep <- keep & !sas_is_missing(df[[items[[j]]$var]])
    }
  }
  df <- df[keep, , drop = FALSE]
  n <- nrow(df)
  if (n == 0L) {
    abort_unsupported("a PROC REPORT step without observations", line)
  }
  text <- lapply(items, function(it) {
    if (it$usage == "analysis") NULL else report_value_text(df[[it$var]], it)
  })
  ranks <- lapply(keyed, function(j) report_item_rank(df[[items[[j]]$var]], text[[j]], items[[j]]))
  ord <- if (length(ranks)) {
    rlang::exec(order, !!!ranks, method = "radix")
  } else {
    seq_len(n)
  }
  sorted <- lapply(ranks, function(r) r[ord])
  # change[[m]]: the key prefix up to the m-th keyed item changes at a row
  change <- vector("list", length(keyed))
  acc <- c(TRUE, rep(FALSE, max(n - 1L, 0L)))
  for (m in seq_along(keyed)) {
    r <- sorted[[m]]
    acc <- acc | c(TRUE, r[-1L] != r[-n])
    change[[m]] <- acc
  }
  # the rows of the report: one per observation (detail) or per cell
  if (spec$detail) {
    gid <- seq_len(n)
  } else {
    gid <- if (length(keyed)) cumsum(change[[length(keyed)]]) else rep(1L, n)
  }
  G <- max(gid)
  first_row <- match(seq_len(G), gid)
  stat_text <- function(it, g, GG) {
    v <- report_cell_stats(as.double(df[[it$var]][ord]), g, GG, it$stat)
    report_value_text(v, it)
  }
  # full_text: the values of the ORDER / GROUP items on every row (a row
  # that starts a page shows them again)
  full_text <- vector("list", length(items))
  cell_text <- lapply(seq_along(items), function(j) {
    it <- items[[j]]
    if (it$usage == "analysis") {
      return(stat_text(it, gid, G))
    }
    t <- text[[j]][ord][first_row]
    if (it$usage %in% c("order", "group")) {
      full_text[[j]] <<- t
      # the value prints on the first row of its run
      m <- match(j, keyed)
      t[!change[[m]][first_row]] <- ""
    }
    t
  })
  rows <- list(
    kind = rep("data", G),
    anchor = seq_len(G),
    sub = rep(0, G),
    lineno = rep(0L, G),
    rule = rep(NA_character_, G),
    brk = rep("", G)
  )
  pieces <- list(list(rows = rows, text = cell_text, valued = NULL, full = full_text))
  # the locations (BEFORE/AFTER, level) that have BREAK rows
  occupied <- character()
  # BREAK and RBREAK rows
  for (b in spec$breaks) {
    if (b$stmt == "rbreak") {
      if (any(b$opts != "summarize")) {
        abort_unsupported("RBREAK options other than SUMMARIZE", b$line)
      }
      lvl <- 0L
      bg <- rep(1L, n)
    } else {
      lvl <- match(b$pos, keyed)
      bg <- cumsum(change[[lvl]])
    }
    if ("suppress" %in% b$opts && lvl > 1L) {
      abort_unsupported("SUPPRESS on a BREAK with ORDER or GROUP items to its left", b$line)
    }
    if ("suppress" %in% b$opts && any(b$opts %in% c("ol", "ul", "dol", "dul"))) {
      abort_unsupported("SUPPRESS together with OL, UL, DOL or DUL", b$line)
    }
    if (b$where == "before" && length(Filter(function(x) x$where == "before", spec$breaks)) > 1L) {
      abort_unsupported("more than one BREAK or RBREAK BEFORE", b$line)
    }
    BG <- max(bg)
    bstart <- match(seq_len(BG), bg)
    bend <- c(bstart[-1L] - 1L, n)
    anchor <- if (b$where == "after") gid[bend] else gid[bstart]
    # deeper breaks come first after a run, last before it
    depth <- if (lvl == 0L) 0L else lvl
    sub <- if (b$where == "after") {
      1 + (length(keyed) + 1L - depth)
    } else {
      -(length(keyed) + 2L - depth)
    }
    if (lvl == 0L) {
      sub <- if (b$where == "after") 1e6 else -1e6
    }
    valued <- vapply(
      seq_along(items),
      function(j) {
        usage[j] == "analysis" || (lvl > 0L && j %in% keyed[seq_len(lvl)])
      },
      NA
    )
    ol <- if ("ol" %in% b$opts) {
      "-"
    } else if ("dol" %in% b$opts) {
      "="
    }
    ul <- if ("ul" %in% b$opts) {
      "-"
    } else if ("dul" %in% b$opts) {
      "="
    }
    seq_kinds <- c(
      if (!is.null(ol)) "ol",
      if ("summarize" %in% b$opts) "summary",
      if (!is.null(ul)) "ul",
      if ("skip" %in% b$opts) "skip",
      if ("page" %in% b$opts) "page"
    )
    if (!length(seq_kinds)) {
      next
    }
    occupied <- c(occupied, paste(b$where, lvl))
    btext <- NULL
    if ("summarize" %in% b$opts) {
      btext <- lapply(seq_along(items), function(j) {
        it <- items[[j]]
        if (it$usage == "analysis") {
          return(stat_text(it, bg, BG))
        }
        if (lvl > 0L && j %in% keyed[seq_len(lvl)]) {
          if ("suppress" %in% b$opts && j == keyed[lvl]) {
            return(rep("", BG))
          }
          return(text[[j]][ord][bstart])
        }
        rep("", BG)
      })
    }
    for (k in seq_along(seq_kinds)) {
      kd <- seq_kinds[k]
      pieces[[length(pieces) + 1L]] <- list(
        rows = list(
          kind = rep(kd, BG),
          anchor = anchor,
          sub = rep(sub, BG),
          lineno = rep(k, BG),
          rule = rep(switch(kd, ol = ol, ul = ul, NA_character_), BG),
          brk = rep(if (lvl == 0L) "_RBREAK_" else b$var, BG)
        ),
        text = if (kd == "summary") btext else NULL,
        valued = valued
      )
    }
  }
  # COMPUTE blocks: their LINE rows at the location of the block, the lines
  # of COMPUTE BEFORE/AFTER _PAGE_ kept for the pager
  page_lines <- list(before = NULL, after = NULL)
  for (cb in spec$computes) {
    if (!length(cb$lines)) {
      next
    }
    if (is.na(cb$pos)) {
      txt <- lapply(cb$lines, report_line_eval, items = items, df = df, ord = ord, bg = 1L, BG = 1L)
      page_lines[[cb$where]] <- list(
        col = vapply(txt, `[[`, 1L, "col"),
        text = vapply(txt, `[[`, "", "text")
      )
      next
    }
    lvl <- if (cb$pos == 0L) 0L else match(cb$pos, keyed)
    if (paste(cb$where, lvl) %in% occupied) {
      abort_unsupported(
        "a COMPUTE block with LINE statements beside BREAK lines at one location",
        cb$line
      )
    }
    if (lvl == 0L && cb$where == "before" && (spec$headline || spec$headskip)) {
      abort_unsupported("COMPUTE BEFORE (the report) with HEADLINE or HEADSKIP", cb$line)
    }
    bg <- if (lvl == 0L) rep(1L, n) else cumsum(change[[lvl]])
    BG <- max(bg)
    bstart <- match(seq_len(BG), bg)
    bend <- c(bstart[-1L] - 1L, n)
    anchor <- if (cb$where == "after") gid[bend] else gid[bstart]
    sub <- if (lvl == 0L) {
      if (cb$where == "after") 1e6 else -1e6
    } else if (cb$where == "after") {
      1 + (length(keyed) + 1L - lvl)
    } else {
      -(length(keyed) + 2L - lvl)
    }
    for (k in seq_along(cb$lines)) {
      lt <- report_line_eval(cb$lines[[k]], items, df, ord, bg, BG, bstart)
      pieces[[length(pieces) + 1L]] <- list(
        rows = list(
          kind = rep("text", BG),
          anchor = anchor,
          sub = rep(sub, BG),
          lineno = rep(10L + k, BG),
          rule = rep(NA_character_, BG),
          brk = rep("", BG),
          ltext = lt$text,
          lcol = rep(lt$col, BG)
        ),
        text = NULL,
        valued = NULL
      )
    }
  }
  out <- report_assemble(pieces, items, spec, line)
  tb <- out$tables[[1L]]
  report_bag <- tb@template@options$report
  report_bag$page_lines <- page_lines
  tb@template <- S7::set_props(tb@template, options = list(report = report_bag))
  out$tables[[1L]] <- tb
  out
}

# The text of one LINE statement `ln` in each of the BG break groups (rows
# `bg` of the sorted data, group starts `bstart`): list(col, text), `col` the
# page column of its first pointer (NA: no pointer, the line is centred in
# the report width), `text` the line from that column on.
report_line_eval <- function(ln, items, df, ord, bg, BG, bstart = 1L) {
  aliases <- vapply(items, `[[`, "", "alias")
  col <- NA_integer_
  have <- 0L
  widths <- rep(0L, BG)
  pieces <- vector("list", length(ln$parts))
  for (k in seq_along(ln$parts)) {
    pt <- ln$parts[[k]]
    if (pt$kind == "at") {
      if (pt$col < 1L || pt$col - 1L < have) {
        abort_unsupported("a LINE pointer to a column already written", ln$line)
      }
      if (is.na(col)) {
        col <- pt$col
      }
      piece <- rep(strrep(" ", pt$col - 1L - have), BG)
      widths <- widths + (pt$col - 1L - have)
      have <- pt$col - 1L
    } else if (pt$kind == "text") {
      piece <- rep(pt$text, BG)
      widths <- widths + nchar(pt$text)
      have <- have + nchar(pt$text)
    } else {
      it <- items[[match(pt$item, aliases)]]
      v <- if (it$usage == "analysis") {
        report_cell_stats(as.double(df[[it$var]][ord]), bg, BG, it$stat)
      } else {
        df[[it$var]][ord][bstart]
      }
      piece <- sas_fmt_apply(v, pt$fmt)
      widths <- widths + nchar(piece)
      have <- have + nchar(piece[1L])
    }
    pieces[[k]] <- piece
    if (length(unique(widths)) > 1L) {
      abort_unsupported("a LINE statement whose parts differ in width between groups", ln$line)
    }
  }
  buf <- if (length(pieces)) do.call(paste0, pieces) else rep("", BG)
  if (is.na(col)) {
    text <- chr_rtrim(buf)
    if (any(startsWith(text, " "))) {
      abort_unsupported("a LINE without a pointer whose text starts with a blank", ln$line)
    }
    return(list(col = NA_integer_, text = text))
  }
  list(col = col, text = chr_rtrim(substring(buf, col)))
}

# All report rows in output order: one radix order over (anchor, sub,
# lineno), the texts of every item gathered once.
report_assemble <- function(pieces, items, spec, line) {
  ni <- length(items)
  rows <- vctrs::vec_rbind(!!!lapply(pieces, function(p) vctrs::new_data_frame(p$rows)))
  sizes <- vapply(pieces, function(p) length(p$rows$kind), 1L)
  piece <- rep(seq_along(pieces), sizes)
  ord <- order(rows$anchor, rows$sub, rows$lineno, method = "radix")
  rows <- vctrs::vec_slice(rows, ord)
  piece <- piece[ord]
  text <- lapply(seq_len(ni), function(j) {
    t <- unlist(
      lapply(seq_along(pieces), function(k) {
        p <- pieces[[k]]
        if (is.null(p$text)) rep("", sizes[k]) else p$text[[j]]
      }),
      use.names = FALSE
    )
    t[ord]
  })
  full <- lapply(seq_len(ni), function(j) {
    t <- unlist(
      lapply(seq_along(pieces), function(k) {
        f <- pieces[[k]]$full[[j]]
        if (is.null(f)) rep(NA_character_, sizes[k]) else f
      }),
      use.names = FALSE
    )
    t[ord]
  })
  valued <- matrix(TRUE, nrow(rows), ni)
  has_v <- which(vapply(pieces, function(p) !is.null(p$valued), NA))
  for (k in has_v) {
    at <- which(piece == k)
    valued[at, ] <- rep(pieces[[k]]$valued, each = length(at))
  }
  tb <- sas_ods_table(
    tibble::tibble(`_BREAK_` = rows$brk[rows$kind %in% c("data", "summary")]),
    name = "Report",
    label = "Detailed and/or summarized report",
    path = "Report.Report",
    context = sas_ods_context(proc = "Report"),
    kind = "base.report",
    cols = sas_ods_cols("_BREAK_", role = "var"),
    options = list(
      report = list(
        items = items,
        kind = rows$kind,
        rule = rows$rule,
        text = text,
        full = full,
        ltext = rows$ltext %||% rep(NA_character_, nrow(rows)),
        lcol = rows$lcol %||% rep(NA_integer_, nrow(rows)),
        valued = valued,
        headline = spec$headline,
        headskip = spec$headskip,
        noheader = spec$noheader,
        split = spec$split,
        line = line
      )
    )
  )
  list(tables = list(tb), data = list(), events = character())
}
