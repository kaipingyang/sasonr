# OPTIONS CENTER for the listing.
#
# Under CENTER each centring unit of a procedure's output moves right by
# floor((LINESIZE - w) / 2), w being the length of its longest line (without
# trailing blanks): a TITLE line, the procedure title, a BY line and a heading
# line above a table are units of one line; a table is one unit (all its lines
# keep their relative position).  The listings of PROC PRINT, MEANS, FREQ,
# TABULATE, CONTENTS and SQL follow this rule.
#
# The listing code of a procedure marks the units: lst_unit() makes its lines
# one unit, lst_lines() makes each line a unit of its own and lst_c()
# concatenates marked listings.  Output without marks cannot be centred: under
# CENTER it fails loud (engine_add_listing()).

lst_unit <- function(lines) {
  lines <- as.character(lines)
  structure(lines, units = rep(1L, length(lines)))
}

lst_lines <- function(lines) {
  lines <- as.character(lines)
  structure(lines, units = seq_along(lines))
}

lst_by_block <- function(blank_before, text) {
  lst_c(lst_lines(blank_before), lst_by(text), lst_lines(""))
}

# A BY line: under CENTER it is written between dashes over the whole line.
lst_by <- function(text) structure(as.character(text), units = 1L, by = TRUE)

# Lines centred on their own with floor rounded up: (LINESIZE - w + 1) %/% 2
# (a PROC CONTENTS heading wider than its table).
lst_lines_up <- function(lines) {
  structure(as.character(lines), units = seq_along(lines), up = rep(TRUE, length(lines)))
}

lst_c <- function(...) {
  parts <- list(...)
  parts <- parts[!vapply(parts, function(p) is.null(p) || !length(p), NA)]
  if (any(vapply(parts, function(p) is.null(attr(p, "units", exact = TRUE)), NA))) {
    return(structure(unlist(lapply(list(...), as.character)), units = NULL))
  }
  # the pieces combined once (a c() per part took time n^2 in the parts)
  units <- lapply(parts, function(p) attr(p, "units", exact = TRUE))
  top <- c(0L, cumsum(unlist(lapply(units, function(u) max(c(0L, u))))))
  # (character parts are combined as they are: no copy without attributes)
  text <- if (all(vapply(parts, is.character, NA))) {
    unlist(parts, use.names = FALSE)
  } else {
    unlist(lapply(parts, as.character), use.names = FALSE)
  }
  structure(
    text %||% character(),
    units = unlist(Map(`+`, units, top[seq_along(units)]), use.names = FALSE) %||% integer(),
    by = unlist(
      lapply(parts, function(p) attr(p, "by", exact = TRUE) %||% rep(FALSE, length(p))),
      use.names = FALSE
    ) %||%
      logical(),
    up = unlist(
      lapply(parts, function(p) attr(p, "up", exact = TRUE) %||% rep(FALSE, length(p))),
      use.names = FALSE
    ) %||%
      logical()
  )
}

lst_marked <- function(lst) length(lst) == 0L || !is.null(attr(lst, "units", exact = TRUE))

lst_center <- function(lst, ls) {
  u <- attr(lst, "units", exact = TRUE)
  out <- as.character(lst)
  by <- attr(lst, "by", exact = TRUE) %||% rep(FALSE, length(out))
  for (i in which(by)) {
    t <- out[i]
    a <- (ls - nchar(t) - 2L) %/% 2L
    if (a < 1L) {
      abort_unsupported("a BY line under OPTIONS CENTER as wide as the line")
    }
    out[i] <- paste0(strrep("-", a), " ", t, " ", strrep("-", ls - nchar(t) - 2L - a))
  }
  if (is.null(u)) {
    return(out)
  }
  # the lines of each unit found once (a which() over all lines per unit took
  # time n^2 in the units)
  nz <- which(nzchar(trimws(out)))
  up <- attr(lst, "up", exact = TRUE) %||% FALSE
  wid <- nchar(chr_rtrim(out))
  for (i in split(nz, factor(u[nz], levels = unique(u[nz])))) {
    w <- max(wid[i])
    off <- max(0L, (ls - w + if (isTRUE(up[i[1]])) 1L else 0L) %/% 2L)
    if (off > 0L) out[i] <- paste0(strrep(" ", off), out[i])
  }
  out
}

#' Append the listing of a procedure to the step's listing, keeping the
#' centring units of both
#' @param ... Listings.
#' @export
#' @keywords internal
sas_rt_lst_c <- function(...) lst_c(...)
