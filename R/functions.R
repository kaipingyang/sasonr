# DATA step function library (beyond the core set in runtime.R).
#
# Every function is vectorised over its arguments (columns in L1/L2 code,
# length-1 values in L3 code). Functions that can raise a SAS data error take
# `.at = c(line, column)` (passed by L3 code) and flag it via rt_error().

# Helpers ---------------------------------------------------------------------

recycle_n <- function(...) {
  args <- list(...)
  n <- if (any(lengths(args) == 0)) 0L else max(lengths(args))
  lapply(args, rep_len, n)
}

chars_of <- function(s) strsplit(s, "")[[1]]

num_args <- function(...) {
  args <- list(...)
  if (length(args) == 0) {
    return(matrix(numeric(), 0, 0))
  }
  args_matrix(args)
}

# Character classes used by ANY*/NOT*/COMPRESS/FINDC/COUNTC modifiers.
class_chars <- function(mods) {
  m <- chars_of(tolower(mods))
  out <- character()
  up <- LETTERS
  lo <- letters
  dg <- as.character(0:9)
  punct <- chars_of("!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~")
  if ("a" %in% m) {
    out <- c(out, up, lo)
  }
  if ("u" %in% m) {
    out <- c(out, up)
  }
  if ("l" %in% m) {
    out <- c(out, lo)
  }
  if ("d" %in% m) {
    out <- c(out, dg)
  }
  if ("s" %in% m) {
    out <- c(out, " ", "\t", "\n", "\r", "\f", "\v")
  }
  if ("h" %in% m) {
    out <- c(out, "\t")
  }
  if ("p" %in% m) {
    out <- c(out, punct)
  }
  if ("n" %in% m) {
    out <- c(out, up, lo, dg, "_")
  }
  if ("f" %in% m) {
    out <- c(out, up, lo, "_")
  }
  if ("x" %in% m) {
    out <- c(out, dg, LETTERS[1:6], letters[1:6])
  }
  if ("c" %in% m) {
    out <- c(out, vapply(c(0:31, 127), function(k) rawToChar(as.raw(k)), "", USE.NAMES = FALSE)[-1])
  }
  unique(out)
}

# Character functions -------------------------------------------------------

#' @export
sas_fn_substrn <- function(x, pos, len = NULL, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("substrn", sys.function(), list(x, pos, len), chr = TRUE))
  }
  x <- if (is.numeric(x)) strip_both(sas_fmt_best(x, 12L)) else x
  has_len <- !is.null(len)
  a <- recycle_n(x, pos, if (has_len) len else NA_real_)
  s <- a[[1]]
  p <- a[[2]]
  l <- a[[3]]
  out <- character(length(s))
  # a missing position or length gives an empty result, as does a length of 0
  # or less; the result is the part of positions p .. p + l - 1 inside the value
  ok <- !is.na(p)
  if (has_len) {
    ok <- ok & !is.na(l)
  }
  i <- which(ok)
  p <- trunc(p[i])
  n <- nchar(s[i])
  e <- if (has_len) p + trunc(l[i]) - 1 else n
  keep <- if (has_len) l[i] > 0 else rep(TRUE, length(i))
  b <- pmax(1, p)
  e <- pmin(e, n)
  keep <- keep & e >= b
  # a missing value has no length: R's error, as in the row-wise code
  if (anyNA(keep)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  i <- i[keep]
  out[i] <- substr(s[i], b[keep], e[keep])
  out
}

#' @export
sas_fn_char <- function(x, pos, .at = NULL) {
  a <- recycle_n(as_sas_chr(x), pos)
  s <- a[[1]]
  # the character at the whole part of the position, a blank when the
  # position itself is outside the value (CHAR('abc', 3.7) is a blank)
  p <- trunc(a[[2]])
  out <- rep(" ", length(s))
  inside <- !is.na(p) & p >= 1 & a[[2]] <= nchar(s)
  # a missing value has no length: R's error, as in the row-wise code
  if (anyNA(inside)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  i <- which(inside)
  out[i] <- substr(s[i], p[i], p[i])
  out
}
#' @export
sas_fn_first <- function(x, .at = NULL) {
  x <- as_sas_chr(x)
  out <- substr(x, 1L, 1L)
  out[!nzchar(out)] <- " "
  out
}

#' @export
sas_fn_compbl <- function(x, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("compbl", sys.function(), list(x), chr = TRUE))
  }
  gsub(" {2,}", " ", as_sas_chr(x))
}

#' @export
sas_fn_compress <- function(x, chars = NULL, mods = NULL, .at = NULL) {
  if (chr_any_wide(x, chars, mods)) {
    return(chr_bytes_call("compress", sys.function(), list(x, chars, mods), chr = TRUE))
  }
  x <- as_sas_chr(x)
  if (is.null(chars) && is.null(mods)) {
    return(gsub(" ", "", x, fixed = TRUE))
  }
  one <- function(a) is.null(a) || (is.character(a) && length(a) == 1L && !is.na(a))
  if (
    length(x) > 1L &&
      is.character(x) &&
      one(chars) &&
      one(mods) &&
      all(validUTF8(c(x, chars, mods)))
  ) {
    return(compress_vec(x, chars %||% "", mods %||% ""))
  }
  compress_chars(x, chars, mods)
}

# COMPRESS with one character list and one modifier string for all values: the
# set is built once (as in compress_chars()) and removed, or kept (K), with
# one stringr call.  Missing values go through compress_chars().
compress_vec <- function(x, cs, md) {
  md <- ascii_lower(md)
  # T trims the trailing blanks of the character list too
  if (grepl("t", md, fixed = TRUE)) {
    cs <- chr_rtrim(cs)
  }
  set <- c(chars_of(cs), class_chars(md))
  if (grepl("i", md, fixed = TRUE)) {
    set <- unique(c(set, ascii_upper(set), ascii_lower(set)))
  }
  set <- unique(set)
  keep <- grepl("k", md, fixed = TRUE)
  s <- x
  na <- is.na(s)
  if (grepl("t", md, fixed = TRUE)) {
    s[!na] <- chr_rtrim(s[!na])
  }
  out <- s
  if (length(set) > 0L) {
    cp <- utf8ToInt(paste(set, collapse = ""))
    esc <- ifelse(cp <= 0xFFFFL, sprintf("\\u%04X", cp), sprintf("\\U%08X", cp))
    cls <- paste0("[", if (keep) "^", paste0(esc, collapse = ""), "]")
    out[!na] <- stringi::stri_replace_all_charclass(s[!na], cls, "")
  } else if (keep) {
    out[!na] <- ""
  }
  if (any(na)) {
    out[na] <- compress_chars(x[na], cs, md)
  }
  attributes(out) <- NULL
  out
}

# COMPRESS with a character list and modifiers per row: every value is split
# into its characters (chr_chars()); a character is removed when it is in the
# set of its row (chr_in_set(): the list and the classes of the modifiers, I:
# either case), or kept when K; T removes trailing blanks first.  A missing
# value is one character, written "NA", that is in the set only of a missing
# list.
compress_chars <- function(x, chars, mods) {
  a <- recycle_n(x, chars %||% "", mods %||% "")
  n <- length(a[[1]])
  if (n == 0L) {
    return(character())
  }
  s <- a[[1]]
  cs <- a[[2]]
  if (!is.character(cs)) {
    stop("non-character argument", call. = FALSE)
  }
  md <- ascii_lower(a[[3]])
  md[is.na(md)] <- ""
  tm <- grepl("t", md, fixed = TRUE)
  # the value is split into characters: text only, unless T trims (and so
  # converts) it first
  if (!is.character(s)) {
    if (!all(tm)) {
      stop("non-character argument", call. = FALSE)
    }
    s <- as.character(s)
  }
  s[tm] <- chr_rtrim(s[tm])
  # T trims the trailing blanks of the character list too
  cs[tm & !is.na(cs)] <- chr_rtrim(cs[tm & !is.na(cs)])
  ch <- chr_chars(s)
  hit <- chr_in_set(ch, chr_chars(cs), md, grepl("i", md, fixed = TRUE))
  keep <- xor(!hit, grepl("k", md, fixed = TRUE)[ch$row])
  chr_join(chr_text(ch$cp[keep]), ch$row[keep], n)
}

# The text of code points (chr_chars()): one character each, "NA" for the
# character of a missing value (as paste() writes it).
chr_text <- function(cp) {
  out <- rep("NA", length(cp))
  ok <- which(cp >= 0L)
  out[ok] <- intToUtf8(cp[ok], multiple = TRUE)
  out
}

# Join the characters `chars` of rows `row` (non-decreasing) into one value
# per row; rows without characters are empty.
chr_join <- function(chars, row, n) {
  out <- character(n)
  if (length(chars)) {
    out[unique(row)] <- stringi::stri_join_list(split(chars, row), sep = "")
  }
  out
}
#' @export
sas_fn_find <- function(x, sub, a3 = NULL, a4 = NULL, .at = NULL) {
  if (chr_any_wide(x, sub, a3, a4)) {
    return(chr_bytes_call("find", sys.function(), list(x, sub, a3, a4)))
  }
  mods <- if (is.character(a3)) {
    a3
  } else if (is.character(a4)) {
    a4
  } else {
    ""
  }
  start <- if (is.numeric(a3)) {
    a3
  } else if (is.numeric(a4)) {
    a4
  } else {
    1
  }
  find_vec(as_sas_chr(x), as_sas_chr(sub), mods, start)
}

# FIND, all rows at once: the T and I modifiers per row, then one fixed search
# from the start position (stringi), or for a negative start the last of the
# non-overlapping matches that starts at or before position -start.  A missing
# value (only from R code) behaves as in the row-wise code: a missing result
# for a backward search, an error for a forward search; a missing substring
# is an invalid pattern.
find_vec <- function(s, sub, mods, start) {
  a <- recycle_n(s, sub, mods, start)
  s <- a[[1]]
  sub <- a[[2]]
  md <- ascii_lower(a[[3]])
  st <- as.double(a[[4]])
  out <- numeric(length(s))
  if (length(s) == 0L) {
    return(out)
  }
  tm <- grepl("t", md, fixed = TRUE)
  if (any(tm)) {
    s[tm] <- chr_rtrim(s[tm])
    sub[tm] <- chr_rtrim(sub[tm])
  }
  im <- grepl("i", md, fixed = TRUE)
  if (any(im)) {
    s[im] <- ascii_lower(s[im])
    sub[im] <- ascii_lower(sub[im])
  }
  st[is.na(st)] <- 1
  st <- trunc(st)
  n <- nchar(s)
  live <- nzchar(sub) & st != 0
  na <- is.na(s) | is.na(sub)
  # (a missing value has no length: every forward search reaches it)
  reach <- live & ((st > 0 & (is.na(n) | st <= n)) | st < 0)
  ev <- which(reach & (is.na(sub) | (is.na(s) & st > 0)))
  if (length(ev)) {
    if (is.na(sub[ev[1]])) {
      stop("invalid 'pattern' argument", call. = FALSE)
    }
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  out[live & na & st < 0] <- NA_real_
  live <- live & !na
  fw <- which(live & st > 0 & st <= n)
  if (length(fw)) {
    k <- stringi::stri_locate_first_fixed(substring(s[fw], st[fw]), sub[fw])[, 1L]
    out[fw] <- ifelse(is.na(k), 0, k + st[fw] - 1)
  }
  bw <- which(live & st < 0)
  if (length(bw)) {
    lim <- pmin(-st[bw], n[bw])
    m <- stringi::stri_locate_all_fixed(s[bw], sub[bw])
    hits <- chr_match_starts(m)
    keep <- !is.na(hits$start) & hits$start <= lim[hits$row]
    h <- hits$start[keep]
    r <- hits$row[keep]
    last <- !duplicated(r, fromLast = TRUE)
    out[bw[r[last]]] <- h[last]
  }
  out
}

# The start positions of a list of match matrices (stringi's stri_locate_all_*):
# list(row, start), in order; a value without a match gives one missing start.
chr_match_starts <- function(m) {
  len <- lengths(m) %/% 2L
  v <- unlist(m, use.names = FALSE)
  id <- rep.int(seq_along(m), 2L * len)
  k <- sequence(2L * len)
  first <- k <= len[id]
  list(row = id[first], start = as.numeric(v[first]))
}

#' @export
sas_fn_findc <- function(x, chars = "", a3 = NULL, a4 = NULL, .at = NULL) {
  if (chr_any_wide(x, chars, a3, a4)) {
    return(chr_bytes_call("findc", sys.function(), list(x, chars, a3, a4)))
  }
  mods <- if (is.character(a3)) {
    a3
  } else if (is.character(a4)) {
    a4
  } else {
    ""
  }
  start <- if (is.numeric(a3)) {
    a3
  } else if (is.numeric(a4)) {
    a4
  } else {
    NA_real_
  }
  findc_vec(as_sas_chr(x), chars, mods, start)
}

# FINDC, all rows at once.  Every value and character list is split into its
# characters (chr_chars()); a character is in the set of its row when it is
# one of the characters of the list or of a class named by the modifiers (I:
# either case).  K or V searches for the characters not in the set; B (with
# no start) searches backward from the end.  A missing value is one character
# that matches only a missing character list, as in the row-wise code.
findc_vec <- function(s, cs, mods, start) {
  a <- recycle_n(s, cs, mods, start)
  n <- length(a[[1]])
  out <- numeric(n)
  if (n == 0L) {
    return(out)
  }
  s <- a[[1]]
  cs <- a[[2]]
  md <- ascii_lower(a[[3]])
  md[is.na(md)] <- ""
  st <- as.double(a[[4]])
  tm <- grepl("t", md, fixed = TRUE)
  if (!is.character(cs)) {
    # the row-wise code splits the list into characters: an error unless T
    # (which trims it as text) comes first
    if (!all(tm)) {
      stop("non-character argument", call. = FALSE)
    }
    cs <- as.character(cs)
  }
  if (any(tm)) {
    s[tm] <- chr_rtrim(s[tm])
    cs[tm] <- chr_rtrim(cs[tm])
  }
  fold <- grepl("i", md, fixed = TRUE)
  neg <- grepl("[kv]", md)
  if (chr_one_set_ok(s, cs, md)) {
    len <- nchar(s, "bytes")
    miss <- is.na(st)
    st[miss] <- if (grepl("b", md[1L], fixed = TRUE)) -len[miss] else 1
    cls <- ascii_set_class(cs[1L], md[1L], neg[1L])
    if (is.null(cls)) {
      return(out)
    }
    return(class_pos_ascii(s, NULL, FALSE, trunc(st), cls = cls))
  }
  ch <- chr_chars(s)
  set <- chr_chars(cs)
  row <- ch$row
  hit <- chr_in_set(ch, set, md, fold)
  hit <- xor(hit, neg[row])
  len <- tabulate(row, n)
  miss <- is.na(st)
  st[miss] <- ifelse(grepl("b", md[miss], fixed = TRUE), -len[miss], 1)
  # the whole part of the start position (FINDC('abc', 'b', 2.5) is 2)
  st <- trunc(st)
  pos <- sequence(len)
  srow <- st[row]
  ok <- hit & ((srow > 0 & pos >= srow) | (srow <= 0 & pos <= -srow))
  q <- which(ok)
  fw <- q[srow[q] > 0]
  fw <- fw[!duplicated(row[fw])]
  bw <- q[srow[q] <= 0]
  bw <- bw[!duplicated(row[bw], fromLast = TRUE)]
  out[row[fw]] <- pos[fw]
  out[row[bw]] <- pos[bw]
  out
}

# Is each character (`ch`, chr_chars() of the values) in the set of its row:
# one of the characters of the row's list (`set`, chr_chars() of the lists)
# or of a class named by its modifiers `md` (lower case, no missing values);
# `fold`: per row, case-insensitive (I).  Classes as class_chars().
chr_in_set <- function(ch, set, md, fold) {
  n <- length(md)
  cp <- ch$cp
  row <- ch$row
  fold_cp <- function(v) ifelse(v >= 65L & v <= 90L, v + 32L, v)
  key <- function(r, v) r * 2^22 + v + 1
  set_cp <- ifelse(fold[set$row], fold_cp(set$cp), set$cp)
  in_list <- !is.na(match(key(row, ifelse(fold[row], fold_cp(cp), cp)), key(set$row, set_cp)))
  # the classes named by each distinct modifier string
  um <- unique(md)
  fl <- vapply(chr_class_names, function(l) grepl(l, um, fixed = TRUE), logical(length(um)))
  fl <- matrix(fl, nrow = length(um))
  if (!any(fl)) {
    return(in_list)
  }
  tab <- chr_class_tab()
  mrow <- match(md, um)[row]
  in_class <- function(v) {
    ok <- which(v >= 0L & v < 128L)
    out <- logical(length(v))
    if (length(ok)) {
      out[ok] <- rowSums(tab[v[ok] + 1L, , drop = FALSE] & fl[mrow[ok], , drop = FALSE]) > 0
    }
    out
  }
  swap <- ifelse(cp >= 65L & cp <= 90L, cp + 32L, ifelse(cp >= 97L & cp <= 122L, cp - 32L, cp))
  in_list | in_class(cp) | (fold[row] & in_class(swap))
}

# The class letters of the modifiers and, built once, the table of the ASCII
# characters in each class (128 x 11, as class_chars()).
chr_class_names <- c("a", "u", "l", "d", "s", "h", "p", "n", "f", "x", "c")
chr_class_tab <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      tab <<- vapply(
        chr_class_names,
        function(l) {
          v <- logical(128L)
          v[utf8ToInt(paste(class_chars(l), collapse = "")) + 1L] <- TRUE
          v
        },
        logical(128L)
      )
    }
    tab
  }
})

# INDEXW and FINDW, all rows at once.  The occurrences of the word in each
# value (overlapping, stringi) are the candidates; one is a word when the
# characters before and after it are delimiters (chr_in_set() of the row's
# delimiter list `dlm` and class modifiers `cls`) or the ends of the value.
# `st` (per row) restricts the candidates as FINDW's start position does (a
# negative start searches backward); `ecount`: the result is the number of
# the word (E) instead of its position.  A missing value or word is compared
# as the row-wise code did: where it is compared with a character, the
# comparison is missing and the call stops with R's error.
word_find <- function(s, w, dlm, cls, st, ecount, err) {
  n <- length(s)
  out <- numeric(n)
  if (any(err)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  k <- nchar(w)
  # Fast path when E (word-count output) is not used and delimiter/class are
  # uniform ASCII across rows: locate candidate word occurrences first and
  # check only the single byte immediately before and after each candidate
  # against a 128-entry ASCII lookup table (avoiding chr_chars() on all rows).
  if (
    !any(ecount) &&
      !anyNA(s) &&
      !anyNA(w) &&
      !anyNA(dlm) &&
      length(kit::funique(dlm)) == 1L &&
      length(kit::funique(cls)) == 1L &&
      all(stringi::stri_enc_isascii(s)) &&
      all(stringi::stri_enc_isascii(w)) &&
      stringi::stri_enc_isascii(dlm[1L])
  ) {
    len <- nchar(s, type = "bytes")
    ok <- which(k > 0L & k <= len)
    if (!length(ok)) {
      return(out)
    }
    dset <- unique(c(chars_of(dlm[1L]), class_chars(cls[1L])))
    dtab <- logical(128L)
    if (length(dset)) {
      cp <- utf8ToInt(paste(dset, collapse = ""))
      cp <- cp[cp >= 0L & cp < 128L]
      dtab[cp + 1L] <- TRUE
    }
    loc <- stringi::stri_locate_all_fixed(s[ok], w[ok], overlap = TRUE)
    cnt <- lengths(loc) %/% 2L
    flat <- unlist(loc, use.names = FALSE)
    start <- flat[rep.int(cumsum(2L * cnt) - 2L * cnt, cnt) + sequence(cnt)]
    crow <- rep.int(ok, cnt)
    keep <- !is.na(start)
    if (!any(keep)) {
      return(out)
    }
    start <- start[keep]
    crow <- crow[keep]
    end <- start + k[crow] - 1L
    stc <- st[crow]
    inrange <- ifelse(stc < 0, end <= -stc, start >= pmax(1, stc))
    if (!any(inrange)) {
      return(out)
    }
    start <- start[inrange]
    end <- end[inrange]
    crow <- crow[inrange]
    stc <- stc[inrange]
    sc <- s[crow]
    before <- start == 1L
    need_b <- which(!before)
    if (length(need_b)) {
      bb <- as.integer(charToRaw(paste0(
        substr(sc[need_b], start[need_b] - 1L, start[need_b] - 1L),
        collapse = ""
      )))
      before[need_b] <- dtab[bb + 1L]
    }
    after <- end == len[crow]
    need_a <- which(before & !after)
    if (length(need_a)) {
      ba <- as.integer(charToRaw(paste0(
        substr(sc[need_a], end[need_a] + 1L, end[need_a] + 1L),
        collapse = ""
      )))
      after[need_a] <- dtab[ba + 1L]
    }
    v <- which(before & after)
    if (!length(v)) {
      return(out)
    }
    back <- stc[v] < 0
    fw <- v[!back][!duplicated(crow[v[!back]])]
    bw <- v[back][!duplicated(crow[v[back]], fromLast = TRUE)]
    hit <- c(fw, bw)
    out[crow[hit]] <- start[hit]
    return(out)
  }
  ch <- chr_chars(s)
  len <- tabulate(ch$row, n)
  base <- cumsum(len) - len
  isd <- chr_in_set(ch, chr_chars(dlm), cls, logical(n))
  ok <- which(!is.na(s) & !is.na(w) & k > 0L & k <= len)
  if (!length(ok)) {
    return(out)
  }
  loc <- stringi::stri_locate_all_fixed(s[ok], w[ok], overlap = TRUE)
  cnt <- lengths(loc) %/% 2L
  # each matrix is stored by column: its starts, then its ends
  flat <- unlist(loc, use.names = FALSE)
  start <- flat[rep.int(cumsum(2L * cnt) - 2L * cnt, cnt) + sequence(cnt)]
  crow <- rep.int(ok, cnt)
  keep <- !is.na(start)
  start <- start[keep]
  crow <- crow[keep]
  end <- start + k[crow] - 1L
  stc <- st[crow]
  inrange <- ifelse(stc < 0, end <= -stc, start >= pmax(1, stc))
  nb <- length(isd)
  before <- start == 1L | isd[pmax(base[crow] + start - 1L, 1L)]
  after <- end == len[crow] | isd[pmin(base[crow] + end + 1L, nb)]
  v <- which(inrange & before & after)
  back <- stc[v] < 0
  fw <- v[!back][!duplicated(crow[v[!back]])]
  bw <- v[back][!duplicated(crow[v[back]], fromLast = TRUE)]
  hit <- c(fw, bw)
  out[crow[hit]] <- start[hit]
  e <- hit[ecount[crow[hit]]]
  if (length(e)) {
    # E: the number of the word counted from the start position in the
    # direction of the search.  Forward: the words that start between the
    # start position and the match (not a word cut by the start position),
    # plus one.  Backward: the words that start between the match and the
    # start position (or the end of the value), not a word cut by it.
    pos <- sequence(len)
    ws <- !isd & (pos == 1L | c(TRUE, isd[-nb]))
    cw <- c(0, cumsum(ws))
    g <- base[crow[e]]
    se <- st[crow[e]]
    m <- start[e]
    a <- pmax(se, 1)
    fwd <- ifelse(
      a >= m,
      1,
      cw[pmin(g + m, nb + 1L)] - cw[pmin(g + a, nb + 1L)] + 1
    )
    lim <- pmin(-se, len[crow[e]])
    # (a word cut by the start position does not count)
    li <- pmax(lim, 1)
    cutw <- lim >= 1 & lim < len[crow[e]] & !isd[pmax(g + li, 1L)] & !isd[pmin(g + li + 1L, nb)]
    bwd <- cw[pmax(pmin(g + lim + 1L, nb + 1L), 1L)] - cw[g + m] - cutw
    out[crow[e]] <- ifelse(se < 0, bwd, fwd)
  }
  out
}

#' @export
sas_fn_indexw <- function(x, word, dlm = " ", .at = NULL) {
  # delimiters with bytes outside ASCII: not supported
  if (chr_any_wide(dlm)) {
    chr_wide_gate("indexw")
  }
  if (chr_any_wide(x, word)) {
    return(chr_bytes_call("indexw", sys.function(), list(x, word, dlm)))
  }
  a <- recycle_n(as_sas_chr(x), word, dlm)
  s <- a[[1]]
  n <- length(s)
  if (n == 0L) {
    return(numeric())
  }
  if (!is.character(s)) {
    stop("non-character argument", call. = FALSE)
  }
  w <- strip_both(a[[2]])
  kw <- nchar(w)
  # a missing value against a one-character word, or a missing word against
  # any character
  err <- (is.na(s) & !is.na(w) & kw == 1L) | (is.na(w) & (is.na(s) | nchar(s) >= 1L))
  d <- a[[3]]
  if (!is.character(d)) {
    # the delimiter list is split into characters only when a match needs
    # it: the first match of a row that is not the whole value
    ok <- which(!is.na(s) & !is.na(w) & kw > 0L)
    first <- stringi::stri_locate_first_fixed(s[ok], w[ok])
    need <- !is.na(first[, 1L]) & !(first[, 1L] == 1L & first[, 2L] == nchar(s[ok]))
    if (any(need) && min(ok[need]) < min(which(err), n + 1L)) {
      stop("non-character argument", call. = FALSE)
    }
    d <- as.character(d)
  }
  word_find(s, w, d, rep("", n), rep(1, n), logical(n), err)
}

#' @export
sas_fn_findw <- function(x, word, dlm = " !$%&()*+,-./;<^|", a4 = "", a5 = 1, .at = NULL) {
  # delimiters with bytes outside ASCII: not supported
  if (chr_any_wide(dlm)) {
    chr_wide_gate("findw")
  }
  # modifiers other than E with values outside ASCII: not supported
  if (chr_any_wide(x, word) && is.character(a4) && any(grepl("[^eE ]", a4))) {
    chr_wide_gate("findw")
  }
  if (chr_any_wide(x, word)) {
    return(chr_bytes_call("findw", sys.function(), list(x, word, dlm, a4, a5)))
  }
  mods <- if (is.character(a4)) a4 else ""
  start <- if (is.numeric(a4)) a4 else a5
  a <- recycle_n(as_sas_chr(x), word, dlm, mods, start)
  s <- a[[1]]
  n <- length(s)
  if (n == 0L) {
    return(numeric())
  }
  md <- ascii_lower(a[[4]])
  md[is.na(md)] <- ""
  fold <- grepl("i", md, fixed = TRUE)
  w <- a[[2]]
  if (!is.character(s)) {
    # I folds (and so converts) the value; otherwise it is split as it is
    if (!all(fold)) {
      stop("non-character argument", call. = FALSE)
    }
    s <- as.character(s)
  }
  s[fold] <- ascii_lower(s[fold])
  w <- ifelse(fold, ascii_lower(w), w)
  w <- strip_both(w)
  # T trims the trailing blanks of the value and of the delimiter list
  tm <- grepl("t", md, fixed = TRUE)
  if (any(tm)) {
    s[tm & !is.na(s)] <- chr_rtrim(s[tm & !is.na(s)])
  }
  st <- as.double(a[[5]])
  st[is.na(st)] <- 1
  st <- trunc(st)
  cls <- gsub("[eiktrb]", "", md)
  k <- nchar(w)
  # the delimiter list is split into characters: text only
  dlm <- a[[3]]
  if (!is.character(dlm)) {
    stop("non-character argument", call. = FALSE)
  }
  if (any(tm)) {
    dlm[tm & !is.na(dlm)] <- chr_rtrim(dlm[tm & !is.na(dlm)])
  }
  # a missing value against a one-character word in the searched range, and
  # a missing word (it has no length) stop the call with R's error
  err <- (is.na(s) & !is.na(w) & k == 1L & ifelse(st < 0, -st >= 1, st <= 1)) | is.na(w)
  word_find(s, w, dlm, cls, st, grepl("e", md, fixed = TRUE), err)
}

#' @export
sas_fn_verify <- function(x, ..., .at = NULL) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("verify", sys.function(), list(x, ...)))
  }
  dots <- list(...)
  s <- as_sas_chr(x)
  # an argument of the set with different values in different rows: the set
  # of each row is made of that row's values
  by_row <- any(vapply(dots, function(a) length(a) > 1L && length(unique(a)) > 1L, TRUE))
  if (by_row) {
    n <- if (length(s)) max(length(s), lengths(dots)) else 0L
    s <- rep_len(s, n)
  } else {
    set <- unique(unlist(lapply(dots, function(a) chars_of(paste(a, collapse = "")))))
  }
  out <- numeric(length(s))
  if (!length(s)) {
    return(out)
  }
  if (!is.character(s)) {
    stop("non-character argument", call. = FALSE)
  }
  # Fast C++ stringi charclass scan for a constant character set on non-NA text
  if (!by_row && !anyNA(s) && all(validUTF8(s))) {
    if (!length(set)) {
      return(as.numeric(nzchar(s)))
    }
    cp <- utf8ToInt(paste(set, collapse = ""))
    esc <- ifelse(cp <= 0xFFFFL, sprintf("\\u%04X", cp), sprintf("\\U%08X", cp))
    neg_cls <- paste0("[^", paste0(esc, collapse = ""), "]")
    pos <- stringi::stri_locate_first_charclass(s, neg_cls)[, 1L]
    pos[is.na(pos)] <- 0L
    return(as.numeric(pos))
  }
  # the position of the first character that is not in the set (a missing
  # value is one character of no set)
  ch <- chr_chars(s)
  q <- if (by_row) {
    # row and code point as one number (code points are below 2^21)
    key <- do.call(paste0, lapply(dots, function(a) rep_len(if (length(a)) paste(a) else "", n)))
    sc <- chr_chars(key)
    which(!(ch$row * 2^21 + ch$cp) %in% (sc$row * 2^21 + sc$cp))
  } else {
    which(!ch$cp %in% utf8ToInt(paste(set, collapse = "")))
  }
  q <- q[!duplicated(ch$row[q])]
  out[ch$row[q]] <- ch$lead[q]
  out
}

#' @export
sas_fn_count <- function(x, sub, mods = "", .at = NULL) {
  if (chr_any_wide(x, sub)) {
    return(chr_bytes_call("count", sys.function(), list(x, sub, mods)))
  }
  a <- recycle_n(as_sas_chr(x), sub, mods)
  s <- a[[1]]
  b <- a[[2]]
  if (anyNA(b)) {
    abort_unsupported("COUNT with a missing substring")
  }
  # arguments that are not character are used as their text
  s <- as.character(s)
  b <- as.character(b)
  md <- ascii_lower(a[[3]])
  tm <- grepl("t", md, fixed = TRUE)
  if (any(tm)) {
    s[tm] <- chr_rtrim(s[tm])
    b[tm] <- chr_rtrim(b[tm])
  }
  im <- grepl("i", md, fixed = TRUE)
  if (any(im)) {
    s[im] <- ascii_lower(s[im])
    b[im] <- ascii_lower(b[im])
  }
  # an empty substring counts 0, also for a missing value
  out <- numeric(length(s))
  hit <- nzchar(b)
  u <- hit & !(is.na(s) | validUTF8(s))
  v <- which(hit & !u)
  out[v] <- as.numeric(stringr::str_count(s[v], stringr::fixed(b[v])))
  # values that are not valid UTF-8: base R's fixed search, one call per
  # distinct substring
  for (bb in unique(b[u])) {
    i <- which(u & b == bb)
    first <- regexpr(bb, s[i], fixed = TRUE)
    out[i] <- ifelse(first > 0L, lengths(gregexpr(bb, s[i], fixed = TRUE)), 0)
  }
  out
}

#' @export
sas_fn_countc <- function(x, chars = "", mods = "", .at = NULL) {
  if (chr_any_wide(x, chars)) {
    return(chr_bytes_call("countc", sys.function(), list(x, chars, mods)))
  }
  a <- recycle_n(as_sas_chr(x), chars %||% "", mods)
  n <- length(a[[1]])
  if (n == 0L) {
    return(numeric())
  }
  s <- a[[1]]
  cs <- a[[2]]
  md <- ascii_lower(a[[3]])
  md[is.na(md)] <- ""
  tm <- grepl("t", md, fixed = TRUE)
  # the list and the value are split into characters: text only, unless T
  # trims (and so converts) them first
  if (!is.character(cs) || !is.character(s)) {
    if (!all(tm)) {
      stop("non-character argument", call. = FALSE)
    }
    s <- as.character(s)
    cs <- as.character(cs)
  }
  s[tm] <- chr_rtrim(s[tm])
  cs[tm] <- chr_rtrim(cs[tm])
  # K or V with a blank and other characters in the list: what is counted is
  # not known
  # (COUNTC('abc', 'a ', 'k') is 1)
  if (any(grepl("[kv]", md) & grepl(" ", cs, fixed = TRUE) & grepl("[^ ]", cs))) {
    abort_unsupported("COUNTC with the K or V modifier and a blank in the character list")
  }
  if (chr_one_set_ok(s, cs, md)) {
    cls <- ascii_set_class(cs[1L], md[1L], grepl("[kv]", md[1L]))
    if (is.null(cls)) {
      return(numeric(n))
    }
    return(as.numeric(stringi::stri_count_regex(s, cls)))
  }
  ch <- chr_chars(s)
  hit <- chr_in_set(ch, chr_chars(cs), md, grepl("i", md, fixed = TRUE))
  # K and V count the characters that are not in the list
  hit <- xor(hit, grepl("[kv]", md)[ch$row])
  as.numeric(tabulate(ch$row[hit], n))
}

# The ASCII characters (codes 1 to 127) that one character list `cs` and one
# modifier string `md` (lower case) select, as chr_in_set() decides for the
# characters of a value (I: either case; `negate`: the other characters), as
# a regular-expression character class; NULL when there are none.  The fast
# paths of COUNTC and FINDC on ASCII values with one list and one modifier
# string use it.
ascii_set_class <- function(cs, md, negate) {
  ch <- chr_chars(intToUtf8(1:127))
  hit <- chr_in_set(ch, chr_chars(cs), md, grepl("i", md, fixed = TRUE))
  if (negate) {
    hit <- !hit
  }
  if (!any(hit)) {
    return(NULL)
  }
  regex_char_class(intToUtf8(ch$cp[hit], multiple = TRUE))
}

# One list and one modifier string for all values, all of them ASCII text
# without missing values (the fast paths of COUNTC and FINDC).
chr_one_set_ok <- function(s, cs, md) {
  n <- length(s)
  n > 0L &&
    class_pos_ascii_ok(s) &&
    is.character(cs) &&
    class_pos_ascii_ok(cs[1L]) &&
    all(cs == cs[1L]) &&
    all(md == md[1L])
}

scan_default_dlm <- " !$%&()*+,-./;<^|"

# The words of SCAN and COUNTW for all values at once.  `s`, `dlm` and `mods`
# have one element per row.  Every value is split into characters
# (chr_chars()); a character is a delimiter when it is in the delimiter list or
# a class of the modifiers (chr_in_set(); I: either case; K: the characters
# not in the set); with Q, delimiters inside quoted substrings are not
# delimiters; with M, trailing blanks are removed first and every delimiter
# separates words (consecutive delimiters give empty words), otherwise a word
# is a run of characters that are not delimiters.  A missing value is one
# character written "NA", as in the row-wise code.
# Returns list(count, word(j)): the number of words per row and a function
# giving the text of word j[row] (j between 1 and count).
scan_split <- function(s, dlm, mods) {
  n <- length(s)
  md <- ascii_lower(mods)
  md[is.na(md)] <- ""
  mm <- grepl("m", md, fixed = TRUE)
  se <- s
  se[mm] <- chr_rtrim(s[mm])
  ch <- chr_chars(se)
  row <- ch$row
  len <- tabulate(row, n)
  if (!is.character(dlm)) {
    # the row-wise code splits the list into characters for values that are
    # not empty
    if (any(len > 0L)) {
      stop("non-character argument", call. = FALSE)
    }
    dlm <- as.character(dlm)
  }
  cls_md <- gsub("[kmbqrot]", "", md)
  fold <- grepl("i", md, fixed = TRUE)
  is_d <- chr_in_set(ch, chr_chars(dlm), cls_md, fold)
  is_d <- xor(is_d, grepl("k", md, fixed = TRUE)[row])
  qm <- grepl("q", md, fixed = TRUE)
  if (any(qm)) {
    is_d[scan_quoted(ch, qm)] <- FALSE
  }
  pos <- sequence(len)
  first <- pos == 1L
  prev_d <- c(TRUE, is_d[-length(is_d)]) | first
  m_row <- mm[row]
  # words that are runs of non-delimiters (no M)
  run_start <- which(!is_d & prev_d & !m_row)
  next_d <- c(is_d[-1L], TRUE) | c(pos[-1L] == 1L, TRUE)
  run_end <- which(!is_d & next_d & !m_row)
  # words between delimiters (M)
  dl <- which(is_d & m_row)
  count <- tabulate(row[run_start], n)
  count[mm] <- tabulate(row[dl], n)[mm] + 1L
  key <- function(r, j) r * 2^31 + j
  run_j <- sequence(tabulate(row[run_start], n))
  dl_j <- sequence(tabulate(row[dl], n))
  word <- function(j) {
    out <- character(n)
    a <- b <- integer(n)
    plain <- which(!mm & j >= 1L & j <= count)
    k <- match(key(plain, j[plain]), key(row[run_start], run_j))
    a[plain] <- pos[run_start[k]]
    b[plain] <- pos[run_end[k]]
    mw <- which(mm & j >= 1L & j <= count)
    kd0 <- match(key(mw, j[mw] - 1L), key(row[dl], dl_j))
    kd1 <- match(key(mw, j[mw]), key(row[dl], dl_j))
    a[mw] <- ifelse(is.na(kd0), 1L, pos[dl[kd0]] + 1L)
    b[mw] <- ifelse(is.na(kd1), len[mw], pos[dl[kd1]] - 1L)
    i <- c(plain, mw)
    i <- i[a[i] <= b[i]]
    out[i] <- substring(se[i], a[i], b[i])
    out[i[is.na(se[i])]] <- "NA"
    out
  }
  list(count = count, word = word)
}

# The characters inside quoted substrings (Q), as flat indices of `ch`: in a
# row with Q, a ' or " outside quotes opens a quoted substring that the next
# same character closes (the quotes included; an unclosed one runs to the end).
# Each round finds the next opening quote of every row at once.  The cost grows
# with the square of the number of quotes in a value (each round scans the
# remaining quotes); values have few quotes, so this is left as it is.
scan_quoted <- function(ch, qm) {
  row <- ch$row
  qi <- which((ch$cp == 39L | ch$cp == 34L) & qm[row])
  inside <- logical(length(row))
  if (!length(qi)) {
    return(inside)
  }
  row_last <- integer(max(row))
  row_last[row] <- seq_along(row)
  after <- integer(max(row))
  repeat {
    cand <- qi[qi > after[row[qi]]]
    if (!length(cand)) {
      break
    }
    open <- cand[!duplicated(row[cand])]
    r <- row[open]
    rest <- cand[ch$cp[cand] == ch$cp[open][match(row[cand], r)] & cand > open[match(row[cand], r)]]
    close <- rest[!duplicated(row[rest])]
    end <- row_last[r]
    end[match(row[close], r)] <- close
    span <- sequence(end - open + 1L, from = open)
    inside[span] <- TRUE
    after[r] <- end
  }
  inside
}

#' @export
sas_fn_countw <- function(x, dlm = scan_default_dlm, mods = "", .at = NULL) {
  dlm <- dlm %||% scan_default_dlm
  # modifiers with values outside ASCII: not supported
  if (chr_any_wide(x, dlm) && any(nzchar(gsub(" ", "", mods)))) {
    chr_wide_gate("countw")
  }
  if (chr_any_wide(x, dlm)) {
    return(chr_bytes_call("countw", sys.function(), list(x, dlm, mods)))
  }
  # Fast C++ stringi path for scalar delimiter & modifiers without Q or K
  if (
    is.character(dlm) &&
      length(dlm) == 1L &&
      !is.na(dlm) &&
      is.character(mods) &&
      length(mods) == 1L
  ) {
    md <- ascii_lower(if (is.na(mods)) "" else mods)
    if (!grepl("q", md, fixed = TRUE) && !grepl("k", md, fixed = TRUE)) {
      sx <- as_sas_chr(x)
      if (!anyNA(sx) && all(validUTF8(sx))) {
        return(countw_fast_ascii(sx, dlm, md))
      }
    }
  }
  a <- recycle_n(as_sas_chr(x), dlm, mods)
  as.numeric(scan_split(a[[1]], a[[2]], a[[3]])$count)
}

# Vectorized C++ COUNTW for pure-ASCII non-NA inputs with scalar delimiter and
# scalar modifiers (no Q or K).
countw_fast_ascii <- function(s, dlm, md) {
  n <- length(s)
  if (n == 0L) {
    return(numeric())
  }
  has_m <- grepl("m", md, fixed = TRUE)
  if (has_m) {
    s <- chr_rtrim(s)
  }
  cls_md <- gsub("[kmbqrot]", "", md)
  dset <- unique(c(chars_of(dlm), class_chars(cls_md)))
  if (grepl("i", md, fixed = TRUE)) {
    dset <- unique(c(dset, ascii_upper(dset), ascii_lower(dset)))
  }
  dset <- unique(dset)
  if (!length(dset)) {
    return(if (has_m) rep(1, n) else as.numeric(nzchar(s)))
  }
  one_d <- length(dset) == 1L
  if (has_m) {
    if (one_d) {
      return(as.numeric(stringi::stri_count_fixed(s, dset) + 1L))
    }
    cp <- utf8ToInt(paste(dset, collapse = ""))
    cls <- paste0("[", paste0(sprintf("\\u%04X", cp), collapse = ""), "]")
    return(as.numeric(stringi::stri_count_charclass(s, cls) + 1L))
  }
  cp <- utf8ToInt(paste(dset, collapse = ""))
  rx <- paste0("[^", paste0(sprintf("\\u%04X", cp), collapse = ""), "]+")
  as.numeric(stringi::stri_count_regex(s, rx))
}

#' @export
sas_fn_scan <- function(x, n, dlm = scan_default_dlm, mods = "", .at = NULL) {
  dlm <- dlm %||% scan_default_dlm
  if (any(grepl("[^abcdfghiklmnpqsuwx ]", tolower(mods)))) {
    abort_unsupported("SCAN modifiers O, R, T")
  }
  # n = 0, missing or not an integer: invalid argument (blank result, _ERROR_)
  bad <- is.na(n) | n == 0 | n != trunc(n)
  if (any(bad)) {
    note_invalid_arg(
      "scan",
      2L,
      .at,
      list(as_sas_chr(x), n),
      rep_len(bad, max(length(x), length(n))),
      numbered = TRUE,
      math = FALSE
    )
  }
  # modifiers with values outside ASCII: not supported
  if (chr_any_wide(x, dlm) && any(nzchar(gsub(" ", "", mods)))) {
    chr_wide_gate("scan")
  }
  if (chr_any_wide(x, dlm)) {
    return(chr_bytes_call("scan", scan_all, list(x, n, dlm, mods), chr = TRUE))
  }
  scan_all(x, n, dlm, mods)
}

# SCAN for all rows: word n (from the end for a negative n; B counts from the
# end for a positive n); an invalid n gives a blank.
scan_all <- function(x, n, dlm, mods) {
  # Fast C++ stringi path for scalar delimiter & modifiers without Q or K
  if (
    is.character(dlm) &&
      length(dlm) == 1L &&
      !is.na(dlm) &&
      is.character(mods) &&
      length(mods) == 1L
  ) {
    md <- ascii_lower(if (is.na(mods)) "" else mods)
    if (!grepl("q", md, fixed = TRUE) && !grepl("k", md, fixed = TRUE)) {
      sx <- as_sas_chr(x)
      if (!anyNA(sx) && all(validUTF8(sx))) {
        return(scan_fast_ascii(sx, n, dlm, md))
      }
    }
  }
  a <- recycle_n(as_sas_chr(x), n, dlm, mods)
  k <- a[[2]]
  out <- character(length(a[[1]]))
  ok <- which(!(is.na(k) | k == 0 | k != trunc(k)))
  if (!length(ok)) {
    return(out)
  }
  sp <- scan_split(a[[1]][ok], a[[3]][ok], a[[4]][ok])
  k <- as.double(k[ok])
  b <- grepl("b", tolower(a[[4]][ok]), fixed = TRUE)
  k[b] <- -k[b]
  k <- ifelse(k < 0, sp$count + k + 1, k)
  j <- ifelse(k >= 1 & k <= sp$count, k, 0)
  out[ok] <- sp$word(as.integer(j))
  out
}

# Vectorized C++ SCAN for pure-ASCII non-NA inputs with scalar delimiter and
# scalar modifiers (no Q or K).
scan_fast_ascii <- function(sx, n, dlm, md) {
  len <- max(length(sx), length(n))
  if (len == 0L || length(sx) == 0L || length(n) == 0L) {
    return(character())
  }
  if (length(sx) != len) {
    sx <- rep_len(sx, len)
  }
  scalar_k <- length(n) == 1L
  kv <- as.double(n)
  if (scalar_k) {
    if (is.na(kv) || kv == 0 || kv != trunc(kv)) {
      return(character(len))
    }
    ok <- NULL
    s <- sx
  } else {
    if (length(kv) != len) {
      kv <- rep_len(kv, len)
    }
    ok <- which(!(is.na(kv) | kv == 0 | kv != trunc(kv)))
    if (!length(ok)) {
      return(character(len))
    }
    if (length(ok) == len) {
      ok <- NULL
      s <- sx
    } else {
      s <- sx[ok]
      kv <- kv[ok]
    }
  }
  has_m <- grepl("m", md, fixed = TRUE)
  has_b <- grepl("b", md, fixed = TRUE)
  if (has_m) {
    s <- chr_rtrim(s)
  }
  if (has_b) {
    kv <- -kv
  }
  cls_md <- gsub("[kmbqrot]", "", md)
  dset <- unique(c(chars_of(dlm), class_chars(cls_md)))
  if (grepl("i", md, fixed = TRUE)) {
    dset <- unique(c(dset, ascii_upper(dset), ascii_lower(dset)))
  }
  dset <- unique(dset)
  m_len <- length(s)
  if (!length(dset)) {
    w <- if (scalar_k) {
      if (kv == 1 || kv == -1) s else character(m_len)
    } else {
      ifelse(kv == 1 | kv == -1, s, "")
    }
  } else {
    one_d <- length(dset) == 1L
    cls <- if (!one_d) {
      cp <- utf8ToInt(paste(dset, collapse = ""))
      paste0("[", paste0(sprintf("\\u%04X", cp), collapse = ""), "]")
    }
    if (scalar_k && kv > 0 && kv < 10000) {
      ki <- as.integer(kv)
      mat <- if (one_d) {
        stringi::stri_split_fixed(s, dset, n = ki + 1L, omit_empty = !has_m, simplify = TRUE)
      } else {
        stringi::stri_split_charclass(s, cls, n = ki + 1L, omit_empty = !has_m, simplify = TRUE)
      }
      if (ncol(mat) >= ki) {
        w <- mat[, ki]
        w[is.na(w)] <- ""
      } else {
        w <- character(m_len)
      }
    } else {
      sp <- if (one_d) {
        stringi::stri_split_fixed(s, dset, omit_empty = !has_m)
      } else {
        stringi::stri_split_charclass(s, cls, omit_empty = !has_m)
      }
      cnt <- lengths(sp)
      if (scalar_k) {
        kv <- rep(kv, m_len)
      }
      neg <- kv < 0
      if (any(neg)) {
        kv[neg] <- cnt[neg] + kv[neg] + 1
      }
      hit <- which(kv >= 1 & kv <= cnt)
      w <- character(m_len)
      if (length(hit)) {
        flat <- unlist(sp, use.names = FALSE)
        off <- cumsum(cnt) - cnt
        w[hit] <- flat[off[hit] + as.integer(kv[hit])]
      }
    }
  }
  if (is.null(ok)) {
    return(w)
  }
  out <- character(len)
  out[ok] <- w
  out
}

#' @export
sas_fn_transtrn <- function(x, from, to, .at = NULL) {
  if (chr_any_wide(x, from, to)) {
    return(chr_bytes_call("transtrn", sys.function(), list(x, from, to), chr = TRUE))
  }
  a <- recycle_n(as_sas_chr(x), as_sas_chr(from), as_sas_chr(to))
  s <- a[[1]]
  f <- a[[2]]
  t <- a[[3]]
  out <- as.character(s)
  # one fixed replacement per distinct pair of from and to; an empty from
  # leaves the value unchanged
  g <- vctrs::vec_group_loc(data.frame(f = f, t = t))
  for (j in seq_len(nrow(g))) {
    i <- g$loc[[j]]
    ff <- f[i[1L]]
    if (nzchar(ff)) {
      out[i] <- gsub(ff, t[i[1L]], s[i], fixed = TRUE)
    }
  }
  out
}

#' @export
sas_fn_translate <- function(x, ..., .at = NULL) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("translate", sys.function(), list(x, ...), chr = TRUE))
  }
  pairs <- list(...)
  x <- as_sas_chr(x)
  # an unpaired last to-argument is ignored
  for (k in seq(1, length(pairs) - 1L, by = 2)) {
    x <- translate_pair(x, pairs[[k]], pairs[[k + 1]])
  }
  x
}

# One to/from pair of TRANSLATE, all rows at once: each character of a value
# that is in the row's from list (its first occurrence) becomes the character
# at the same position of the to list, or a blank beyond its end.  One
# stringi::stri_trans_char() call per distinct pair of lists, with the
# repeated from characters dropped (the first occurrence decides) and the to
# list padded with blanks; characters are code points, so byte text (values
# outside ASCII, chr_bytes_call()) maps byte by byte.  A missing argument is
# one character written "NA".
translate_pair <- function(x, to, from) {
  a <- recycle_n(x, to, from)
  n <- length(a[[1]])
  if (n == 0L) {
    return(character())
  }
  if (!is.character(a[[1]]) || !is.character(a[[2]]) || !is.character(a[[3]])) {
    stop("non-character argument", call. = FALSE)
  }
  # a missing value: one character (a noncharacter code point) written "NA"
  na_ch <- "\ufdd0"
  any_na <- anyNA(a[[1]]) || anyNA(a[[2]]) || anyNA(a[[3]])
  if (any_na && any(grepl(na_ch, unlist(a), fixed = TRUE))) {
    abort_unsupported("TRANSLATE of a missing value together with the character U+FDD0")
  }
  na_fix <- function(v) {
    v[is.na(v)] <- na_ch
    v
  }
  s <- na_fix(a[[1]])
  t <- na_fix(a[[2]])
  f <- na_fix(a[[3]])
  out <- s
  # one pair of lists for all rows (constant to and from, the usual call):
  # one group without grouping
  loc <- if (length(to) == 1L && length(from) == 1L) {
    list(seq_len(n))
  } else {
    vctrs::vec_group_loc(data.frame(t = t, f = f))$loc
  }
  for (i in loc) {
    fc <- strsplit(f[i[1L]], "", fixed = TRUE)[[1]]
    if (!length(fc)) {
      next
    }
    tc <- c(strsplit(t[i[1L]], "", fixed = TRUE)[[1]], rep(" ", length(fc)))[seq_along(fc)]
    keep <- !duplicated(fc)
    out[i] <- stringi::stri_trans_char(
      s[i],
      paste(fc[keep], collapse = ""),
      paste(tc[keep], collapse = "")
    )
  }
  if (any_na) {
    out <- gsub(na_ch, "NA", out, fixed = TRUE)
  }
  attributes(out) <- NULL
  out
}

#' @export
sas_fn_propcase <- function(x, dlm = " /-(.\t", .at = NULL) {
  a <- recycle_n(as_sas_chr(x), dlm)
  s <- a[[1]]
  n <- length(s)
  if (n == 0L) {
    return(character())
  }
  low <- tolower(s)
  d <- a[[2]]
  # ASCII values and one ASCII delimiter list: the first character and every
  # character after a delimiter in upper case, by one regular expression
  if (chr_one_set_ok(s, d, "")) {
    after <- if (nzchar(d[1L])) {
      paste0("|(?<=", regex_char_class(chars_of(d[1L])), ")")
    }
    return(gsub(paste0("(?:^", after, ")([a-z])"), "\\U\\1", low, perl = TRUE))
  }
  ch <- chr_chars(low)
  len <- tabulate(ch$row, n)
  if (!is.character(d) && any(len > 0L)) {
    stop("non-character argument", call. = FALSE)
  }
  # the first character and every character after a delimiter in upper case
  dc <- chr_chars(as.character(d))
  key <- function(r, v) r * 2^22 + v + 1
  first <- ch$lead == 1
  prev <- c(-2L, ch$cp[-length(ch$cp)])
  up <- first | !is.na(match(key(ch$row, prev), key(dc$row, dc$cp)))
  txt <- chr_text(ch$cp)
  txt[up] <- toupper(txt[up])
  out <- chr_join(txt, ch$row, n)
  # a value without characters is returned as it is
  out[len == 0L] <- low[len == 0L]
  out
}

# a zero-length value (from TRIMN, STRIP, ...) has length 0; variables and literals are at least 1 long;
# the length counts bytes (chr_bytes())
#' @export
sas_fn_lengthc <- function(x, .at = NULL) as.numeric(chr_bytes(as_sas_chr(x)))
#' @export
sas_fn_lengthm <- function(x, .at = NULL) sas_fn_lengthc(x)

#' @export
sas_fn_repeat <- function(x, n, .at = NULL) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("repeat", sys.function(), list(x, n), chr = TRUE))
  }
  a <- recycle_n(as_sas_chr(x), n)
  s <- a[[1]]
  k <- a[[2]]
  out <- character(length(s))
  # the value and n more copies, at most 32767 characters; a missing or
  # negative n or an empty value gives an empty result
  i <- which(!is.na(k) & k >= 0 & nzchar(s))
  times <- pmin(trunc(k[i]), ceiling(32767 / nchar(s[i]))) + 1
  out[i] <- substr(strrep(s[i], times), 1L, 32767L)
  out
}

#' @export
sas_fn_quote <- function(x, q = "\"", .at = NULL) {
  sx <- as_sas_chr(x)
  if (length(q) == 1L && is.character(sx) && all(validUTF8(sx))) {
    if (!length(sx)) {
      return(character())
    }
    g <- substr(q, 1L, 1L)
    if (is.na(g) || !g %in% c("'", "\"")) {
      g <- "\""
    }
    return(paste0(g, stringi::stri_replace_all_fixed(sx, g, strrep(g, 2L)), g))
  }
  a <- recycle_n(sx, q)
  s <- a[[1]]
  qq <- substr(a[[2]], 1L, 1L)
  qq[is.na(qq) | !qq %in% c("'", "\"")] <- "\""
  out <- character(length(s))
  for (g in c("'", "\"")) {
    i <- which(qq == g)
    out[i] <- paste0(g, gsub(g, strrep(g, 2), s[i], fixed = TRUE), g)
  }
  out
}

#' @export
sas_fn_dequote <- function(x, .at = NULL) {
  s <- as_sas_chr(x)
  out <- as.character(s)
  attributes(out) <- NULL
  q <- substr(out, 1L, 1L)
  # a value that starts with a quote: the text up to the matching quote, with
  # doubled quotes written once
  for (g in c("'", "\"")) {
    i <- which(q == g)
    if (!length(i)) {
      next
    }
    t <- substring(out[i], 2L)
    m <- regexpr(paste0("^(?:[^", g, "]++|", g, g, ")*+"), t, perl = TRUE)
    out[i] <- gsub(strrep(g, 2), g, substr(t, 1L, attr(m, "match.length")), fixed = TRUE)
  }
  out
}
# the characters of an ANY*/NOT* class; "w" is the printable class (blank to tilde)
any_class_chars <- function(mods) {
  if (identical(mods, "w")) {
    return(intToUtf8(32:126, multiple = TRUE))
  }
  class_chars(mods)
}

class_pos <- function(x, mods, negate, start) {
  # values with bytes outside ASCII (outside a byte-text call): each character
  # has a class (class_table_wide) and positions count bytes
  wide_mode <- chr_any_wide(x)
  s <- as_sas_chr(x)
  set <- any_class_chars(mods)
  n <- if (length(s) == 0L || length(start) == 0L) 0L else max(length(s), length(start))
  if (is.character(start) && any(!is.na(rep_len(start, n)))) {
    stop("non-numeric argument to mathematical function", call. = FALSE)
  }
  s <- rep_len(s, n)
  st <- rep_len(as.double(start), n)
  out <- numeric(n)
  big <- !is.na(st) & abs(st) >= 2^31
  st[is.na(st)] <- 1
  st <- trunc(st)
  rows <- which(!big)
  if (wide_mode && length(rows)) {
    s[rows] <- class_pos_wide_check(s[rows], rows, mods)
  }
  # ASCII values without missing ones: one regular-expression search per value
  if (!wide_mode && length(rows) && class_pos_ascii_ok(s[rows])) {
    out[rows] <- class_pos_ascii(s[rows], set, negate, st[rows])
    out[big] <- NA_real_
    return(out)
  }
  ch <- chr_chars(s[rows], wide_mode)
  row <- rows[ch$row]
  cp <- ch$cp
  # a character of the class: ASCII by the set; outside ASCII by the table
  # (values with bytes outside ASCII) or never (byte text); a missing value
  # is one character of no class
  ascii_tab <- logical(128L)
  ascii_tab[utf8ToInt(paste(set, collapse = "")) + 1L] <- TRUE
  hit <- logical(length(cp))
  a <- cp >= 0L & cp < 128L
  hit[a] <- ascii_tab[cp[a] + 1L]
  if (wide_mode) {
    w <- cp >= 128L
    hit[w] <- class_of_wide(cp[w], mods)
  }
  if (negate) {
    hit <- !hit
  }
  srow <- st[row]
  ok <- hit & ((srow > 0 & ch$lead >= srow) | (srow < 0 & ch$lead <= -srow))
  q <- which(ok)
  fw <- q[srow[q] > 0]
  fw <- fw[!duplicated(row[fw])]
  bw <- q[srow[q] < 0]
  bw <- bw[!duplicated(row[bw], fromLast = TRUE)]
  out[row[fw]] <- ch$lead[fw]
  out[row[bw]] <- ch$lead[bw]
  out[big] <- NA_real_
  out
}

# class_pos() for character values that are all ASCII and none missing.
class_pos_ascii_ok <- function(s) {
  is.character(s) && !anyNA(s) && !any(chr_wide(s))
}

# The position of the first character of the class (`set`; any other
# character when `negate`) at or after position st (st > 0), or of the last
# one at or before position -st (st < 0); 0 when there is none or st is 0.
# `st` is whole and not missing; the values are ASCII, one byte a character.
# `cls`: the class as a regular expression instead of `set` and `negate`.
class_pos_ascii <- function(s, set, negate, st, cls = regex_char_class(set, negate)) {
  out <- numeric(length(s))
  len <- nchar(s, "bytes")
  fw <- which(st > 0 & st <= len)
  if (length(fw)) {
    p <- st[fw]
    one <- p == 1
    sub <- s[fw]
    sub[!one] <- substr(sub[!one], p[!one], len[fw][!one])
    m <- stringi::stri_locate_first_regex(sub, cls)[, 1L]
    hit <- !is.na(m)
    out[fw[hit]] <- m[hit] + p[hit] - 1
  }
  bw <- which(st < 0 & len > 0)
  if (length(bw)) {
    q <- pmin(-st[bw], len[bw])
    sub <- substr(s[bw], 1L, q)
    m <- stringi::stri_locate_last_regex(sub, cls)[, 1L]
    hit <- !is.na(m)
    out[bw[hit]] <- m[hit]
  }
  out
}
# index, the code point and the position of the character (its first byte
# when `bytes`; a missing value is one character of code point -1).
chr_chars <- function(s, bytes = FALSE) {
  na <- is.na(s)
  cps <- stringi::stri_enc_toutf32(s)
  cps[na] <- list(-1L)
  len <- lengths(cps)
  row <- rep.int(seq_along(s), len)
  cp <- as.integer(unlist(cps, use.names = FALSE))
  nb <- if (bytes) {
    1L + (cp >= 0x80L) + (cp >= 0x800L) + (cp >= 0x10000L)
  } else {
    rep.int(1L, length(cp))
  }
  excl <- cumsum(nb) - nb
  first <- cumsum(len) - len + 1L
  base <- excl[first[len > 0L]]
  base_row <- integer(length(s))
  base_row[len > 0L] <- base
  list(row = row, cp = cp, lead = as.numeric(excl - base_row[row] + 1L))
}

# The checks of ANY* and NOT* on values with bytes outside ASCII, in the order
# the values are read (`rows`: their row numbers): a value whose bytes are not
# valid UTF-8 or a character outside ASCII whose class is not documented
# fails loud, and a missing value is an error; the first such value decides.
# Returns the UTF-8 text of the values.
class_pos_wide_check <- function(s, rows, mods) {
  chr_utf8(character())
  u <- enc2utf8(s)
  inval <- !is.na(u) & !validUTF8(u)
  u[inval] <- NA_character_
  ch <- chr_chars(u, TRUE)
  w <- which(ch$cp >= 128L)
  undoc <- ch$row[w[is.na(class_of_wide(ch$cp[w], mods))]]
  ev <- c(which(inval), which(is.na(s)), undoc)
  if (length(ev)) {
    r <- min(ev)
    if (inval[r]) {
      abort_unsupported("a character value whose bytes are not valid UTF-8")
    }
    if (is.na(s[r])) {
      stop("missing value where TRUE/FALSE needed", call. = FALSE)
    }
    abort_unsupported(
      "a character class function with a character outside ASCII whose class is not documented"
    )
  }
  u
}

# A PCRE character class of the single characters `set` (escaped by code
# point), or of every other character when `negate`.
regex_char_class <- function(set, negate = FALSE) {
  paste0(
    "[",
    if (negate) "^",
    paste0("\\x{", sprintf("%X", utf8ToInt(paste(set, collapse = ""))), "}", collapse = ""),
    "]"
  )
}

# Character values that are all ASCII and none missing (the vectorised paths
# of the character functions; anything else keeps its row-wise path).
chr_ascii_all <- function(x) is.character(x) && !anyNA(x) && !any(chr_wide(x))

# column of class_table_wide (R/any_classes.R) for each ANY*/NOT* class
class_wide_col <- c(
  a = "alpha",
  u = "upper",
  l = "lower",
  p = "punct",
  s = "space",
  ad = "alnum",
  d = "digit",
  w = "print"
)

# class of a character outside ASCII: TRUE/FALSE, or NA when not documented.
# The table covers U+00A0..U+00FF and a few other code points; for
# U+1D11E only the alpha and punctuation classes are documented (neither).
class_of_wide <- function(cp, mods) {
  col <- class_wide_col[[mods]]
  out <- class_table_wide[[col]][match(cp, class_table_wide$cp)]
  if (col %in% c("alpha", "punct")) {
    out[cp == 0x1D11E] <- FALSE
  }
  out
}

#' @export
sas_fn_anyalpha <- function(x, start = 1, .at = NULL) class_pos(x, "a", FALSE, start)
#' @export
sas_fn_anydigit <- function(x, start = 1, .at = NULL) class_pos(x, "d", FALSE, start)
#' @export
sas_fn_anyalnum <- function(x, start = 1, .at = NULL) class_pos(x, "ad", FALSE, start)
#' @export
sas_fn_anyspace <- function(x, start = 1, .at = NULL) class_pos(x, "s", FALSE, start)
#' @export
sas_fn_anyprint <- function(x, start = 1, .at = NULL) class_pos(x, "w", FALSE, start)
#' @export
sas_fn_anypunct <- function(x, start = 1, .at = NULL) class_pos(x, "p", FALSE, start)
#' @export
sas_fn_anyupper <- function(x, start = 1, .at = NULL) class_pos(x, "u", FALSE, start)
#' @export
sas_fn_anylower <- function(x, start = 1, .at = NULL) class_pos(x, "l", FALSE, start)
#' @export
sas_fn_notalpha <- function(x, start = 1, .at = NULL) class_pos(x, "a", TRUE, start)
#' @export
sas_fn_notdigit <- function(x, start = 1, .at = NULL) class_pos(x, "d", TRUE, start)
#' @export
sas_fn_notalnum <- function(x, start = 1, .at = NULL) class_pos(x, "ad", TRUE, start)
#' @export
sas_fn_notspace <- function(x, start = 1, .at = NULL) class_pos(x, "s", TRUE, start)
#' @export
sas_fn_notupper <- function(x, start = 1, .at = NULL) class_pos(x, "u", TRUE, start)
#' @export
sas_fn_notlower <- function(x, start = 1, .at = NULL) class_pos(x, "l", TRUE, start)
#' @export
sas_fn_notprint <- function(x, start = 1, .at = NULL) class_pos(x, "w", TRUE, start)
#' @export
sas_fn_notpunct <- function(x, start = 1, .at = NULL) class_pos(x, "p", TRUE, start)

# element k + 1 is the character of code k; code 0 gives an empty string
byte_lut <- c(
  "",
  vapply(
    1:255,
    function(k) iconv(rawToChar(as.raw(k)), "latin1", "UTF-8"),
    "",
    USE.NAMES = FALSE
  )
)

#' @export
sas_fn_byte <- function(n, .at = NULL) {
  out <- rep(" ", length(n))
  if (!length(n)) {
    return(out)
  }
  ok <- !is.na(n) & !(n < 0 | n > 255) & n != 0
  if (any(ok)) {
    # a value in (0, 1) truncates to byte 0, which gives an empty string
    k <- as.integer(n[ok])
    out[ok] <- byte_lut[k + 1L]
  }
  out
}
#' @export
sas_fn_rank <- function(x, .at = NULL) {
  s <- as_sas_chr(x)
  n <- length(s)
  if (n == 0L) {
    return(numeric())
  }
  out <- rep(32, n)
  na <- is.na(s)
  if (any(na)) {
    out[na] <- NA_real_
  }
  nz <- which(!na & nzchar(s))
  if (!length(nz)) {
    return(out)
  }
  first <- substr(s[nz], 1L, 1L)
  wide <- chr_wide(first)
  if (!any(wide)) {
    out[nz] <- as.numeric(charToRaw(paste0(first, collapse = "")))
    return(out)
  }
  asc <- which(!wide)
  if (length(asc)) {
    out[nz[asc]] <- as.numeric(charToRaw(paste0(first[asc], collapse = "")))
  }
  # the first character is read as UTF-8 bytes: a single latin1 or bytes
  # character above 127 is not a UTF-8 character and gives a missing value
  wide <- which(wide)
  one_byte <- Encoding(first[wide]) %in% c("latin1", "bytes")
  if (any(one_byte)) {
    out[nz[wide[one_byte]]] <- NA_real_
  }
  utf <- wide[!one_byte]
  if (length(utf)) {
    cp <- utf8ToInt(paste0(first[utf], collapse = ""))
    if (length(cp) != length(utf) || anyNA(cp)) {
      abort_unsupported("RANK of a value that is not valid UTF-8")
    }
    out[nz[utf]] <- as.numeric(cp)
  }
  out
}

#' @export
sas_fn_ifc <- function(cond, a, b, m = NULL, .at = NULL) {
  ab <- recycle_n(cond, as_sas_chr(a), as_sas_chr(b), if (is.null(m)) "" else as_sas_chr(m))
  out <- ifelse(sas_true(ab[[1]]), ab[[2]], ab[[3]])
  if (!is.null(m)) {
    out[is.na(ab[[1]])] <- ab[[4]][is.na(ab[[1]])]
  }
  out
}
#' @export
sas_fn_ifn <- function(cond, a, b, m = NULL, .at = NULL) {
  ab <- recycle_n(cond, as.numeric(a), as.numeric(b), if (is.null(m)) NA_real_ else as.numeric(m))
  out <- ifelse(sas_true(ab[[1]]), ab[[2]], ab[[3]])
  if (!is.null(m)) {
    out[is.na(ab[[1]])] <- ab[[4]][is.na(ab[[1]])]
  }
  out
}

#' @export
sas_fn_choosec <- function(k, ..., .at = NULL) {
  vals <- lapply(list(...), as_sas_chr)
  ab <- rlang::exec(recycle_n, k, !!!vals)
  n <- length(ab[[1L]])
  nc <- length(vals)
  if (n == 0L) {
    return(character())
  }
  j <- floor(ab[[1L]])
  out <- rep("", n)
  ok <- !is.na(j) & j != 0 & abs(j) <= nc
  if (any(ok)) {
    idx <- which(ok)
    col <- as.integer(j[idx])
    neg <- col < 0L
    if (any(neg)) {
      col[neg] <- nc + col[neg] + 1L
    }
    for (c_idx in unique(col)) {
      rows <- idx[col == c_idx]
      out[rows] <- ab[[c_idx + 1L]][rows]
    }
  }
  out
}
#' @export
sas_fn_choosen <- function(k, ..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  nc <- ncol(m)
  if (nr == 0L) {
    return(numeric())
  }
  j <- floor(rep_len(k, nr))
  out <- rep(NA_real_, nr)
  ok <- !is.na(j) & j != 0 & abs(j) <= nc
  if (any(ok)) {
    idx <- which(ok)
    col <- as.integer(j[idx])
    neg <- col < 0L
    if (any(neg)) {
      col[neg] <- nc + col[neg] + 1L
    }
    out[idx] <- m[idx + (col - 1L) * nr]
  }
  out
}

#' @export
sas_fn_whichc <- function(x, ..., .at = NULL) {
  vals <- lapply(list(...), as_sas_chr)
  ab <- rlang::exec(recycle_n, as_sas_chr(x), !!!vals)
  n <- length(ab[[1L]])
  if (n == 0L) {
    return(numeric())
  }
  target <- chr_rtrim(ab[[1L]])
  out <- rep(0, n)
  todo <- seq_len(n)
  for (j in seq_along(vals)) {
    if (!length(todo)) {
      break
    }
    hit <- chr_rtrim(ab[[j + 1L]][todo]) == target[todo]
    hit[is.na(hit)] <- FALSE
    if (any(hit)) {
      out[todo[hit]] <- as.numeric(j)
      todo <- todo[!hit]
    }
  }
  out
}
#' @export
sas_fn_whichn <- function(x, ..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  xx <- rep_len(x, nr)
  out <- rep(0, nr)
  na_x <- is.na(xx)
  if (any(na_x)) {
    out[na_x] <- NA_real_
  }
  todo <- which(!na_x)
  for (j in seq_len(ncol(m))) {
    if (!length(todo)) {
      break
    }
    hit <- m[todo, j] == xx[todo]
    hit[is.na(hit)] <- FALSE
    if (any(hit)) {
      out[todo[hit]] <- as.numeric(j)
      todo <- todo[!hit]
    }
  }
  out
}

#' @export
sas_fn_compare <- function(a, b, mods = "", .at = NULL) {
  # values with bytes outside ASCII: compared byte by byte (byte text)
  if (chr_any_wide(a, b)) {
    return(chr_bytes_call("compare", sys.function(), list(a, b, mods)))
  }
  ab <- recycle_n(as_sas_chr(a), as_sas_chr(b), mods)
  x <- ab[[1]]
  y <- ab[[2]]
  md <- tolower(ab[[3]])
  nrow <- length(x)
  if (nrow == 0L) {
    return(numeric())
  }
  # control characters: their padding and order are not established
  if (any(grepl("[\\x01-\\x1f\\x7f]", c(x, y), perl = TRUE, useBytes = TRUE))) {
    abort_unsupported("COMPARE of a value with a control character (not supported)")
  }
  # a missing value given in R: the previous row-wise code stopped on it
  if (anyNA(x) || anyNA(y)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  # N: a name literal ('...'n) compares as the name, case-insensitively
  nm <- grepl("n", md, fixed = TRUE)
  if (any(nm)) {
    unname_lit <- function(z) {
      t <- strip_both(z)
      lit <- grepl("^([\"']).*\\1[nN]$", t)
      z[lit] <- substr(t[lit], 2L, nchar(t[lit]) - 2L)
      z
    }
    x[nm] <- unname_lit(x[nm])
    y[nm] <- unname_lit(y[nm])
    md[nm] <- paste0(md[nm], "i")
  }
  # I: ASCII letters only, in every locale
  im <- grepl("i", md, fixed = TRUE)
  x[im] <- ascii_lower(x[im])
  y[im] <- ascii_lower(y[im])
  lm <- grepl("l", md, fixed = TRUE)
  x[lm] <- sub("^ +", "", x[lm])
  y[lm] <- sub("^ +", "", y[lm])
  cm <- grepl(":", md, fixed = TRUE)
  if (any(cm)) {
    m <- pmin(nchar(chr_rtrim(x[cm])), nchar(chr_rtrim(y[cm])))
    x[cm] <- substr(x[cm], 1L, m)
    y[cm] <- substr(y[cm], 1L, m)
  }
  # the shorter value is padded with blanks to the length of the longer one
  nx <- nchar(x)
  ny <- nchar(y)
  n <- pmax(nx, ny)
  xp <- if (any(nx < n)) paste0(x, strrep(" ", n - nx)) else x
  yp <- if (any(ny < n)) paste0(y, strrep(" ", n - ny)) else y
  out <- numeric(nrow)
  open <- which(xp != yp)
  if (!length(open)) {
    return(out)
  }
  # binary search over prefixes finds the first differing position of all open
  # rows in ceil(log2(max_len)) C calls; each character is one byte (ASCII or
  # U+0000..U+00FF byte text from chr_bytes_call())
  xo <- xp[open]
  yo <- yp[open]
  lo <- rep(1L, length(open))
  hi <- n[open]
  while (any(lo < hi)) {
    mid <- (lo + hi) %/% 2L
    same <- substr(xo, lo, mid) == substr(yo, lo, mid)
    lo[same] <- mid[same] + 1L
    hi[!same] <- mid[!same]
  }
  a1 <- utf8ToInt(paste0(substr(xo, lo, lo), collapse = ""))
  b1 <- utf8ToInt(paste0(substr(yo, lo, lo), collapse = ""))
  k <- as.numeric(lo)
  out[open] <- ifelse(a1 < b1, -k, k)
  out
}


#' @export
sas_fn_symget <- function(symtab, name, .at = NULL) {
  rt <- .fn_sink$state()
  vapply(
    as_sas_chr(name),
    function(nm0) {
      # trailing blanks are ignored; a leading blank makes the name invalid (blank result,
      # NOTE "Invalid argument to function SYMGET(' mv ')", _ERROR_)
      nm <- chr_rtrim(nm0)
      if (!nzchar(nm)) {
        rt$stop_step <- TRUE
        .fn_sink$error("ERROR: The macro variable name is either all blank or missing.")
      }
      if (nchar(nm) > 32) {
        rt$stop_step <- TRUE
        .fn_sink$error(sprintf(
          "ERROR: Symbolic variable name %s must be 32 or fewer characters long.",
          toupper(substr(nm, 1L, 33L))
        ))
      }
      v <- if (nchar(nm) > 32 || !grepl("^[A-Za-z_][A-Za-z0-9_]*$", nm)) {
        NULL
      } else {
        fn_macro_lookup(symtab, tolower(nm))
      }
      if (is.null(v)) {
        note_invalid_arg(
          "symget",
          NULL,
          .at,
          args = list(if (nzchar(nm)) nm0 else " "),
          math = FALSE,
          trim = FALSE
        )
        return("")
      }
      fn_macro_unmask(v)
    },
    "",
    USE.NAMES = FALSE
  )
}

# Regular expressions (PRX) ----------------------------------------------------

# The PRXPARSE ids live in the session: `session` (an explicit sas_session())
# or the session of the running submission.  Outside a submission and without
# `session` there are no ids (NULL): a pattern text still works, an id fails.
prx_state <- function(session) {
  if (!is.null(session)) {
    return(session$rt)
  }
  # outside a run there are no PRXPARSE ids (a direct call's diagnostic
  # state, zzz_fn_layer.R, holds none)
  if (!fn_in_session()) NULL else fn_cfg()$rt
}

prx_no_session <- function(fname) {
  rlang::abort(
    paste0(
      fname,
      "() with a pattern id needs the session that holds the PRXPARSE ids: ",
      "pass `session = ` (a sas_session()) outside sas_run()."
    ),
    class = "sasonr_error"
  )
}

prx_compile <- function(re, rt = NULL, fname = "PRX") {
  if (is.null(rt)) {
    rt <- if (!fn_in_session()) NULL else fn_cfg()$rt
  }
  if (is.numeric(re)) {
    if (is.null(rt)) {
      prx_no_session(fname)
    }
    p <- rt$prx[[as.character(re)]]
    if (is.null(p)) {
      abort_runtime("PRX regular-expression id was not created by PRXPARSE")
    }
    return(p)
  }
  re <- strip_both(re)
  key <- paste0("re:", re)
  if (!is.null(rt) && !is.null(rt$prx_cache[[key]])) {
    return(rt$prx_cache[[key]])
  }
  sub <- FALSE
  if (startsWith(re, "s/") || startsWith(re, "s|")) {
    sub <- TRUE
    re <- substring(re, 2L)
  }
  d <- substr(re, 1L, 1L)
  if (d %in% c(letters, LETTERS, as.character(0:9), " ", "\\") || !nzchar(d)) {
    abort_unsupported(paste0("regular expression without delimiters: ", re))
  }
  parts <- character()
  cur <- ""
  i <- 2L
  ch <- chars_of(re)
  while (i <= length(ch)) {
    if (ch[i] == "\\" && i < length(ch)) {
      cur <- paste0(cur, if (ch[i + 1L] == d) d else paste0("\\", ch[i + 1L]))
      i <- i + 2L
      next
    }
    if (ch[i] == d) {
      parts <- c(parts, cur)
      cur <- ""
      i <- i + 1L
      next
    }
    cur <- paste0(cur, ch[i])
    i <- i + 1L
  }
  flags <- cur
  if (length(parts) < (if (sub) 2L else 1L)) {
    abort_syntax(paste0("invalid regular expression ", re))
  }
  pat <- parts[1]
  # Perl constructs that SAS PRX does not accept (named groups) and invalid patterns
  if (grepl("\\(\\?P?<[A-Za-z]", pat, perl = TRUE)) {
    return(NULL)
  }
  ok <- tryCatch(
    {
      regexpr(pat, "", perl = TRUE)
      TRUE
    },
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
  if (!ok) {
    return(NULL)
  }
  if (grepl("x", flags, fixed = TRUE)) {
    pat <- paste0("(?x)", pat)
  }
  if (grepl("s", flags, fixed = TRUE)) {
    pat <- paste0("(?s)", pat)
  }
  if (grepl("m", flags, fixed = TRUE)) {
    pat <- paste0("(?m)", pat)
  }
  out <- list(
    pattern = pat,
    icase = grepl("i", flags, fixed = TRUE),
    sub = sub,
    repl = if (sub) gsub("\\$([0-9])", "\\\\\\1", parts[2]) else NULL
  )
  if (!is.null(rt)) {
    if (is.null(rt$prx_cache)) {
      rt$prx_cache <- list()
    }
    rt$prx_cache[[key]] <- out
  }
  out
}

# An invalid regular expression (PRXMATCH, PRXCHANGE): sasonr does not write
# the Perl compiler's diagnostic to the log, so it fails loud.
prx_invalid_note <- function(fname, args, .at) {
  abort_unsupported(
    sprintf(
      "%s() of an invalid regular expression (the Perl diagnostic in the log is not supported)",
      toupper(fname)
    ),
    .at[1] %||% NULL
  )
}

#' @export
sas_fn_prxparse <- function(re, .at = NULL, session = NULL) {
  rt <- prx_state(session)
  if (is.null(rt)) {
    prx_no_session("PRXPARSE")
  }
  # a constant pattern is compiled once per call site: the third element of
  # `.at` (from the translator) names the site, whose later calls return the
  # id of the first one
  site <- if (length(.at) >= 3L && !is.na(.at[3])) as.character(.at[3])
  if (!is.null(site)) {
    id <- rt$prx_site[[site]]
    if (is.null(id)) {
      id <- sas_fn_prxparse(re[1], .at = .at[1:2], session = session)
      if (!is.na(id)) {
        rt$prx_site[[site]] <- id
      }
    }
    return(rep(id, length(re)))
  }
  vapply(
    re,
    function(r) {
      if (is.null(rt$prx)) {
        rt$prx <- list()
      }
      p <- prx_compile(r, rt, "PRXPARSE")
      if (is.null(p)) {
        prx_invalid_note("prxparse", list(r), .at)
        return(NA_real_)
      }
      id <- length(rt$prx) + 1
      rt$prx[[as.character(id)]] <- p
      id
    },
    0,
    USE.NAMES = FALSE
  )
}

#' @export
sas_fn_prxmatch <- function(re, x, .at = NULL, session = NULL) {
  rt <- prx_state(session)
  x <- as_sas_chr(x)
  ab <- recycle_n(re, x)
  n <- length(ab[[2]])
  out <- rep(NA_real_, n)
  # one compiled pattern per distinct pattern (or id), matched against all
  # its rows at once; a missing pattern gives a missing result
  loc <- if (n == 0L) {
    list()
  } else if (length(re) == 1L) {
    list(seq_len(n))
  } else {
    vctrs::vec_group_loc(ab[[1]])$loc
  }
  rows_group_apply(loc, function(i) {
    r <- ab[[1]][i[1L]]
    if (is.na(r)) {
      return()
    }
    p <- prx_compile(r, rt, "PRXMATCH")
    if (is.null(p)) {
      prx_invalid_note("prxmatch", list(r, ab[[2]][i[1L]]), .at)
      return()
    }
    k <- regexpr(p$pattern, ab[[2]][i], perl = TRUE, ignore.case = p$icase)
    out[i] <<- as.numeric(pmax(as.vector(k), 0L))
  })
  out
}

#' @export
sas_fn_prxchange <- function(re, times, x, .at = NULL, session = NULL) {
  rt <- prx_state(session)
  x <- as_sas_chr(x)
  ab <- recycle_n(re, times, x)
  n <- length(ab[[3]])
  out <- character(n)
  # one compiled pattern per distinct pattern and number of replacements,
  # applied to all its rows at once
  loc <- if (n == 0L) {
    list()
  } else if (length(re) == 1L && length(times) == 1L) {
    list(seq_len(n))
  } else {
    vctrs::vec_group_loc(data.frame(r = ab[[1]], t = ab[[2]]))$loc
  }
  rows_group_apply(loc, function(i) {
    i1 <- i[1L]
    p <- prx_compile(ab[[1]][i1], rt, "PRXCHANGE")
    if (is.null(p)) {
      prx_invalid_note("prxchange", list(ab[[1]][i1], ab[[2]][i1], ab[[3]][i1]), .at)
      return()
    }
    if (!p$sub) {
      abort_runtime("PRXCHANGE needs a substitution (s/.../.../)")
    }
    k <- ab[[2]][i1]
    s <- ab[[3]][i]
    if (is.na(k)) {
      return()
    }
    if (k == -1 || k >= 2^31) {
      out[i] <<- gsub(p$pattern, p$repl, s, perl = TRUE, ignore.case = p$icase)
      return()
    }
    if (k < 0) {
      # an ERROR per value is written, the result is blank and the step
      # continues (-1E300 and below: invalid argument, see fn_policy)
      if (k > -1e300) {
        msg <- sprintf(
          "ERROR: Argument 2 to the routine PRXCHANGE, the maximum number of replacements, must be nonnegative but the value is %s.",
          trimws(sas_fmt_best(k, 12L))
        )
        for (j in seq_along(i)) {
          .fn_sink$error(msg)
        }
      }
      return()
    }
    k <- trunc(k)
    out[i] <<- if (k == 0) s else prx_replace_first(s, p, k)
  })
  out
}

# The first `k` matches of the pattern `p` in each value replaced, every
# match found in the original text and replaced on its own text (sub() of the
# matched piece), all values at once.
prx_replace_first <- function(s, p, k) {
  # a missing value (from R code): stops, as the value-by-value code did
  if (anyNA(s)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  m <- gregexpr(p$pattern, s, perl = TRUE, ignore.case = p$icase)
  st <- unlist(m, use.names = FALSE)
  len <- unlist(lapply(m, attr, "match.length"), use.names = FALSE)
  row <- rep.int(seq_along(s), lengths(m))
  keep <- !is.na(st) & st > 0L & sequence(lengths(m)) <= k
  out <- s
  if (!any(keep)) {
    return(out)
  }
  st <- st[keep]
  len <- len[keep]
  row <- row[keep]
  piece <- substr(s[row], st, st + len - 1L)
  rep_txt <- sub(p$pattern, p$repl, piece, perl = TRUE, ignore.case = p$icase)
  # the text before each match: from the end of the previous match of the
  # same value (or the start)
  first <- !duplicated(row)
  from <- c(1L, (st + len)[-length(st)])
  from[first] <- 1L
  seg <- paste0(substr(s[row], from, st - 1L), rep_txt)
  last <- !duplicated(row, fromLast = TRUE)
  rows <- row[last]
  body <- vapply(split(seg, factor(row, levels = rows)), paste, "", collapse = "")
  out[rows] <- paste0(body, substring(s[rows], (st + len)[last]))
  out
}

# Numeric functions ------------------------------------------------------------

#' @export
sas_fn_modz <- function(a, b, .at = NULL) {
  n <- recycled_n(a, b)
  a <- rep_len(as.numeric(a), n)
  b <- rep_len(as.numeric(b), n)
  zero <- !is.na(b) & b == 0
  if (any(zero & !is.na(a))) {
    note_invalid_arg("modz", NULL, .at, list(a, b), zero & !is.na(a))
  }
  mod_domain_check("MODZ", a, b, exact_only = FALSE)
  out <- mod_exact(a, b)
  out[zero] <- NA_real_
  out
}

# Remainder a - b * trunc(a / b) with one rounding (a fused multiply-add).
mod_exact <- function(a, b) {
  q <- trunc(a / b)
  out <- rep(NA_real_, length(a))
  ok <- !is.na(a) & !is.na(b) & b != 0
  out[ok] <- stats_fma(-b[ok], q[ok], a[ok])
  out
}

# Supported domain of MOD and MODZ (registry status partial).  MODZ: the
# arguments lie within 1E-140..1E140 in magnitude and a / b is not an integer
# unless the remainder is exactly 0 (the result is then 0 where the exact
# remainder is a few ulps).  MOD (`exact_only`) additionally needs arguments
# that are multiples of 2^-10 below 2^53 in magnitude (their remainder is exact,
# so the fuzz cannot change it) or a remainder that the fuzz rule sets to 0.
mod_domain_check <- function(fname, a, b, exact_only, fuzz_zero = NULL) {
  ok <- !is.na(a) & !is.na(b) & b != 0
  if (!any(ok)) {
    return(invisible())
  }
  aa <- a[ok]
  bb <- b[ok]
  rng <- function(x) x == 0 | (abs(x) >= 1e-140 & abs(x) <= 1e140)
  bad <- !(rng(aa) & rng(bb))
  qq <- aa / bb
  # the remainder only inside the range (the emulated fma fails loud outside it)
  r <- rep(NA_real_, length(aa))
  r[!bad] <- stats_fma(-bb[!bad], trunc(qq[!bad]), aa[!bad])
  bad <- bad | (!bad & qq == trunc(qq) & r != 0)
  if (exact_only) {
    dy <- function(x) abs(x) < 2^53 & (x * 1024) == trunc(x * 1024)
    fz <- if (is.null(fuzz_zero)) FALSE else fuzz_zero[ok]
    bad <- bad | !(dy(aa) & dy(bb) | fz)
  }
  if (any(bad)) {
    i <- which(bad)[1]
    abort_unsupported(sprintf(
      "%s(%s, %s): outside the supported domain (%s)",
      fname,
      format(aa[i], digits = 17),
      format(bb[i], digits = 17),
      if (exact_only) {
        "arguments that are multiples of 2**-10 below 2**53, or a remainder of 0 after fuzzing"
      } else {
        "magnitudes 1E-140..1E140; a / b not an integer unless the remainder is 0"
      }
    ))
  }
  invisible()
}

# Order statistics (MEDIAN, LARGEST, SMALLEST, PCTL) ---------------------------
#
# The non-missing values of every row of the argument matrix in ascending (or
# descending) order, missing values last: one radix ordering of (row, value)
# for the whole matrix; equal values keep their argument order.
row_sorted <- function(m, decreasing = FALSE) {
  nr <- nrow(m)
  nc <- ncol(m)
  if (!nr || !nc) {
    return(m)
  }
  v <- as.vector(m)
  # sort +0 and -0 as one key value: negating v for a descending sort turns
  # -0 into +0 and would reverse the order of equal signed zeros; the key
  # keeps the sign of the zero that LARGEST(1, -0, 0) picks.
  key <- v
  key[key == 0] <- 0
  o <- collapse::radixorder(rep.int(seq_len(nr), nc), if (decreasing) -key else key, na.last = TRUE)
  matrix(v[o], nr, nc, byrow = TRUE)
}

# The value at position j of every sorted row (missing where j is NA).
row_pick <- function(s, j) {
  out <- rep(NA_real_, nrow(s))
  ok <- which(!is.na(j))
  out[ok] <- s[cbind(ok, j[ok])]
  out
}

# Positions of the result among n sorted values: j1 alone, or the mean of j1
# and j2.  MEDIAN: the middle value, or the mean of the two middle values.
median_pos <- function(n) {
  odd <- n %% 2 == 1
  list(
    j1 = ifelse(n == 0, NA_real_, ifelse(odd, (n + 1) / 2, n / 2)),
    j2 = ifelse(n > 0 & !odd, n / 2 + 1, NA_real_)
  )
}

# PCTL (definition 5): with np = n p / 100 and j its integer part, the value
# j + 1 when np has a fraction (above 1E-12), else the mean of the values j
# and j + 1 (the first value for j = 0, the last for j = n).
pctl_pos <- function(p, n) {
  q <- p / 100
  j1 <- j2 <- rep(NA_real_, length(n))
  ok <- !is.na(q) & n > 0 & q >= 0 & q <= 1
  np <- n * q
  j <- floor(np)
  frac <- ok & np - j > 1e-12
  j1[frac] <- pmin(n[frac], j[frac] + 1)
  rest <- ok & !frac
  lo <- rest & j == 0
  j1[lo] <- 1
  hi <- rest & j >= n
  j1[hi] <- n[hi]
  mid <- which(rest & j > 0 & j < n)
  j1[mid] <- j[mid]
  j2[mid] <- j[mid] + 1
  list(j1 = j1, j2 = j2)
}

# Policy codes (fn_policy.R) of order statistics: "?" where the result is a
# zero picked among zeros of both signs (which zero is returned is not
# established; the mean of two zeros is -0 only when both are -0), "inv" where
# the sum of the two values of a mean overflows in a DATA step (an invalid
# argument), "?" where that overflow is evaluated in a WHERE expression (SAS
# stops there with a floating-point exception, so the value is not computed),
# and, for MEDIAN (`median`), "?" where a value of the mean or the mean is a
# subnormal number.  Only rows that can have such a result are sorted.
os_dom <- function(m, pos, decreasing = FALSE, median = FALSE) {
  nr <- nrow(m)
  out <- rep("ok", nr)
  if (!nr || !ncol(m)) {
    return(out)
  }
  am <- abs(m)
  # no zero, no huge value (and for MEDIAN no tiny value): nothing to check
  sp <- if (median) am < 2^-1020 | am >= 2^1022 else am == 0 | am >= 2^1022
  if (!any(sp, na.rm = TRUE)) {
    return(out)
  }
  isz <- !is.na(m) & m == 0
  neg <- isz & 1 / m < 0
  nneg <- rowSums(neg)
  npos <- rowSums(isz) - nneg
  big <- rowSums(am >= 2^1022, na.rm = TRUE) > 0
  tiny <- if (median) rowSums(m != 0 & am < 2^-1020, na.rm = TRUE) > 0 else FALSE
  rows <- which((nneg > 0 & npos > 0) | big | tiny)
  if (!length(rows)) {
    return(out)
  }
  s <- row_sorted(m[rows, , drop = FALSE], decreasing)
  a <- row_pick(s, pos$j1[rows])
  b <- row_pick(s, pos$j2[rows])
  pair <- !is.na(b)
  nn <- nneg[rows]
  np <- npos[rows]
  sub <- function(x) !is.na(x) & x != 0 & abs(x) < 2^-1022
  r <- (a + b) / 2
  code <- rep("ok", length(rows))
  over <- pair & is.finite(a) & is.finite(b) & is.infinite(a + b)
  code[over] <- if (isTRUE(.fn_state$where)) "?" else "inv"
  zero1 <- !pair & !is.na(a) & a == 0 & nn > 0 & np > 0
  zero2 <- pair & a == 0 & b == 0 & nn >= 2 & np > 0
  code[zero1 | zero2] <- "?"
  if (median) {
    code[pair & (sub(a) | sub(b) | sub(r))] <- "?"
  }
  out[rows] <- code
  out
}

# The result at the positions `pos` of the sorted rows; a mean of two values
# is their sum divided by 2 (one rounding).
os_value <- function(m, pos, decreasing = FALSE) {
  s <- row_sorted(m, decreasing)
  out <- row_pick(s, pos$j1)
  two <- which(!is.na(pos$j2))
  if (length(two)) {
    b <- s[cbind(two, pos$j2[two])]
    out[two] <- (out[two] + b) / 2
  }
  out
}

#' @export
sas_fn_median <- function(..., .at = NULL) {
  m <- num_args(...)
  if (!nrow(m)) {
    return(numeric())
  }
  os_value(m, median_pos(rowSums(!is.na(m))))
}
# DATA step moment functions: the moment kernel (stats_exact.R) with the
# DATA step derivation.  CSS and what follows from it (VAR, STD, STDERR, CV,
# SKEWNESS, KURTOSIS) are supported only for at most 9 non-missing arguments
# of magnitude 0 or 1E-140..1E140: other rows fail loud.  USS (a plain
# sequential sum of squares) has no such limit.  Rows with an argument of
# magnitude 1E300 or more are invalid (fn_policy.R sets them to missing) and
# are not computed.
ds_moments <- function(fname, m, css_based = TRUE) {
  if (!nrow(m) || !ncol(m)) {
    return(stats_moments(matrix(numeric(), 0, 1), "datastep"))
  }
  m[rowSums(abs(m) >= 1e300, na.rm = TRUE) > 0, ] <- NA_real_
  if (css_based) {
    n <- rowSums(!is.na(m))
    big <- which(n > 9)
    if (length(big)) {
      abort_unsupported(sprintf(
        "%s() of %d non-missing values: supported for at most 9",
        toupper(fname),
        n[big[1]]
      ))
    }
    ax <- abs(m[!is.na(m)])
    if (any(ax != 0 & (ax < 1e-140 | ax > 1e140))) {
      abort_unsupported(sprintf(
        "%s() of values beyond 1E140 or below 1E-140 in magnitude (not supported)",
        toupper(fname)
      ))
    }
  }
  stat <- switch(fname, skewness = "skew", kurtosis = "kurt", fname)
  stats_moments(m, "datastep", need = stat)
}

#' @export
sas_fn_std <- function(..., .at = NULL) ds_moments("std", num_args(...))$std
#' @export
sas_fn_var <- function(..., .at = NULL) ds_moments("var", num_args(...))$var
#' @export
sas_fn_stderr <- function(..., .at = NULL) ds_moments("stderr", num_args(...))$stderr
#' @export
sas_fn_cv <- function(..., .at = NULL) ds_moments("cv", num_args(...))$cv
#' @export
sas_fn_range <- function(..., .at = NULL) {
  m <- num_args(...)
  if (!nrow(m)) {
    return(numeric())
  }
  # the largest minus the smallest non-missing value (kit's parallel maximum
  # and minimum keep the first of equal values); all missing: missing
  cols <- lapply(seq_len(ncol(m)), function(j) m[, j])
  out <- rlang::exec(kit::fpmax, !!!cols, na.rm = TRUE) -
    rlang::exec(kit::fpmin, !!!cols, na.rm = TRUE)
  out[rowSums(!is.na(m)) == 0] <- NA_real_
  out
}
#' @export
sas_fn_css <- function(..., .at = NULL) ds_moments("css", num_args(...))$css
#' @export
sas_fn_uss <- function(..., .at = NULL) ds_moments("uss", num_args(...), css_based = FALSE)$uss
#' @export
sas_fn_geomean <- function(..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  out <- rep(NA_real_, nr)
  cnt <- integer(nr)
  has_neg <- logical(nr)
  has_zero <- logical(nr)
  s <- numeric(nr)
  for (j in seq_len(ncol(m))) {
    v <- m[, j]
    ok <- !is.na(v)
    if (!any(ok)) {
      next
    }
    neg <- ok & v < 0
    if (any(neg)) {
      has_neg <- has_neg | neg
    }
    z <- ok & v == 0
    if (any(z)) {
      has_zero <- has_zero | z
    }
    pos <- ok & v > 0 & !has_neg & !has_zero
    if (any(pos)) {
      # sequential double sum of log(v) matching stats_seq_sum(log(v))
      s[pos] <- log(v[pos]) + s[pos]
    }
    cnt <- cnt + ok
  }
  valid <- cnt > 0L & !has_neg
  out[valid & has_zero] <- 0
  pos_out <- valid & !has_zero
  if (any(pos_out)) {
    out[pos_out] <- exp(s[pos_out] / cnt[pos_out])
  }
  out
}
#' @export
sas_fn_harmean <- function(..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  out <- rep(NA_real_, nr)
  cnt <- integer(nr)
  has_neg <- logical(nr)
  has_zero <- logical(nr)
  s <- numeric(nr)
  for (j in seq_len(ncol(m))) {
    v <- m[, j]
    ok <- !is.na(v)
    if (!any(ok)) {
      next
    }
    neg <- ok & v < 0
    if (any(neg)) {
      has_neg <- has_neg | neg
    }
    z <- ok & v == 0
    if (any(z)) {
      has_zero <- has_zero | z
    }
    pos <- ok & v > 0 & !has_neg & !has_zero
    if (any(pos)) {
      # sequential double sum of 1/v matching stats_seq_sum(1/v)
      s[pos] <- (1 / v[pos]) + s[pos]
    }
    cnt <- cnt + ok
  }
  valid <- cnt > 0L & !has_neg
  out[valid & has_zero] <- 0
  pos_out <- valid & !has_zero
  if (any(pos_out)) {
    out[pos_out] <- cnt[pos_out] / s[pos_out]
  }
  out
}
#' @export
sas_fn_skewness <- function(..., .at = NULL) {
  sk <- ds_moments("skewness", num_args(...))$skew
  # A guard, not a fitted rule.  For symmetric argument lists the kernel can
  # leave a rounding residue of about 1E-15 where the skewness is 0, and no
  # threshold on the result separates such residues from small non-zero
  # results.  Results below 1E-12 in magnitude therefore fail loud.
  if (any(!is.na(sk) & sk != 0 & abs(sk) < 1e-12)) {
    abort_unsupported(
      "SKEWNESS() with a result below 1E-12 in magnitude (possibly a rounding residue of 0; not supported)"
    )
  }
  sk
}
#' @export
sas_fn_kurtosis <- function(..., .at = NULL) ds_moments("kurtosis", num_args(...))$kurt

kth <- function(k, m, decreasing) {
  if (!nrow(m)) {
    return(numeric())
  }
  # the k-th value (k truncated) of the sorted non-missing values
  os_value(m, kth_pos(k, m), decreasing)
}
kth_pos <- function(k, m) {
  j <- trunc(rep_len(k, nrow(m)))
  n <- rowSums(!is.na(m))
  j[is.na(j) | j < 1 | j > n] <- NA_real_
  list(j1 = j, j2 = rep(NA_real_, length(j)))
}
#' @export
sas_fn_largest <- function(k, ..., .at = NULL) kth(k, num_args(...), TRUE)
#' @export
sas_fn_smallest <- function(k, ..., .at = NULL) kth(k, num_args(...), FALSE)
#' @export
sas_fn_ordinal <- function(k, ..., .at = NULL) {
  m <- num_args(...)
  n <- nrow(m)
  p <- ncol(m)
  out <- rep(NA_real_, n)
  j <- trunc(rep_len(k, n))
  ok <- which(!is.na(j) & j >= 1 & j <= p)
  if (!length(ok)) {
    return(out)
  }
  # the values of the rows, row after row; one sort of all rows: missing
  # values first in their order (._ . .A ... .Z), then the numbers; equal
  # keys keep their argument order
  v <- as.vector(t(m[ok, , drop = FALSE]))
  code <- sas_miss_code(v)
  code[is.na(code)] <- 99L
  key <- v
  key[is.na(key)] <- 0
  o <- order(rep(seq_along(ok), each = p), code, key, method = "radix")
  out[ok] <- v[o[(seq_along(ok) - 1L) * p + j[ok]]]
  out
}

#' @export
sas_fn_cmiss <- function(..., .at = NULL) {
  args <- list(...)
  n <- max(lengths(args))
  out <- numeric(n)
  for (a in args) {
    out <- out + rep_len(as.numeric(sas_is_missing(a)), n)
  }
  out
}

#' @export
sas_fn_fact <- function(n, .at = NULL) {
  bad <- !is.na(n) & (n < 0 | n != trunc(n) | n > 170)
  out <- suppressWarnings(factorial(n))
  out[bad] <- NA_real_
  out
}
#' @export
sas_fn_comb <- function(n, r, .at = NULL) {
  out <- choose(n, r)
  out[
    is.na(n) | is.na(r) | r > n | r < 0 | n < 0 | n >= 2^53 | r >= 2^53 | is.infinite(out)
  ] <- NA_real_
  out
}
#' @export
sas_fn_perm <- function(n, r = NULL, .at = NULL) {
  if (is.null(r)) factorial(n) else factorial(n) / factorial(n - r)
}
#' @export
sas_fn_gamma <- function(x, .at = NULL) {
  bad <- !is.na(x) & x <= 0 & x == trunc(x)
  out <- suppressWarnings(gamma(x))
  # negative arguments by the reflection formula
  neg <- !is.na(x) & x < 0 & !bad
  if (any(neg)) {
    out[neg] <- pi / (sin(pi * x[neg]) * suppressWarnings(gamma(1 - x[neg])))
  }
  out[bad | is.infinite(out)] <- NA_real_
  out
}
#' @export
sas_fn_lgamma <- function(x, .at = NULL) {
  # The last digits of LGAMMA are supported for the integers up to 100, 0.5
  # and the extremes (at most 1E-300, at least 1E300); other positive
  # arguments fail loud
  unk <- which(
    !is.na(x) &
      x > 0 &
      !(x == trunc(x) & x <= 100) &
      x != 0.5 &
      x > 1e-300 &
      x < 1e300
  )
  if (length(unk)) {
    abort_unsupported(sprintf(
      "LGAMMA(%s): the last digits of LGAMMA for this argument are not known",
      format(x[unk[1]], digits = 17)
    ))
  }
  lgamma(x)
}
#' @export
sas_fn_beta <- function(a, b, .at = NULL) beta(a, b)
#' @export
sas_fn_gcd <- function(..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  out <- rep(NA_real_, nr)
  ok <- which(rowSums(is.na(m) | abs(m) >= 2^53) == 0L)
  if (!length(ok)) {
    return(out)
  }
  # a single argument is returned truncated, with its sign
  a <- trunc(m[ok, 1L])
  if (ncol(m) > 1L) {
    a <- abs(a)
    for (j in 2L:ncol(m)) {
      b <- abs(trunc(m[ok, j]))
      nz <- which(b != 0)
      while (length(nz)) {
        aa <- a[nz]
        bb <- b[nz]
        a[nz] <- bb
        b[nz] <- aa %% bb
        nz <- nz[b[nz] != 0]
      }
    }
  }
  out[ok] <- a
  out
}
#' @export
sas_fn_lcm <- function(..., .at = NULL) {
  m <- num_args(...)
  nr <- nrow(m)
  if (nr == 0L) {
    return(numeric())
  }
  out <- rep(NA_real_, nr)
  ok <- which(rowSums(is.na(m) | abs(m) >= 2^53) == 0L)
  if (!length(ok)) {
    return(out)
  }
  # a single argument is returned truncated, with its sign
  acc <- trunc(m[ok, 1L])
  if (ncol(m) > 1L) {
    acc <- abs(acc)
    for (j in 2L:ncol(m)) {
      b <- abs(trunc(m[ok, j]))
      z <- acc == 0 | b == 0
      if (any(z)) {
        acc[z] <- 0
      }
      pos <- which(!z & is.finite(acc))
      if (length(pos)) {
        ga <- acc[pos]
        gb <- b[pos]
        nz <- seq_along(pos)
        while (length(nz)) {
          aa <- ga[nz]
          bb <- gb[nz]
          ga[nz] <- bb
          gb[nz] <- aa %% bb
          nz <- nz[gb[nz] != 0]
        }
        acc[pos] <- (acc[pos] / ga) * b[pos]
      }
    }
  }
  acc[!is.finite(acc) | acc > 2^53] <- NA_real_
  out[ok] <- acc
  out
}
#' @export
sas_fn_divide <- function(a, b, .at = NULL) {
  ab <- recycle_n(as.numeric(a), as.numeric(b))
  out <- ab[[1]] / ab[[2]]
  # x/0 and overflow: .I (positive) or .M (negative); 0/0: .
  # division by zero: the sign of the numerator only (1/-0 is .I)
  z0 <- !is.na(ab[[2]]) & ab[[2]] == 0 & !is.na(ab[[1]]) & ab[[1]] != 0
  out[z0] <- ifelse(ab[[1]][z0] > 0, Inf, -Inf)
  out[!is.na(out) & out == Inf] <- sas_missing("I")
  out[!is.na(out) & out == -Inf] <- sas_missing("M")
  z <- !is.na(ab[[2]]) & ab[[2]] == 0
  out[z & !is.na(ab[[1]]) & ab[[1]] == 0] <- NA_real_
  # a missing numerator is passed through (special missing values kept); a missing denominator gives .
  na <- is.na(ab[[1]])
  out[na] <- ab[[1]][na]
  out[!na & is.na(ab[[2]])] <- ab[[2]][!na & is.na(ab[[2]])]
  out
}

trig <- function(f, name, dom = NULL) {
  force(f)
  force(dom)
  function(x, .at = NULL) {
    bad <- if (is.null(dom)) rep(FALSE, length(x)) else !is.na(x) & !rlang::exec(dom, x)
    out <- suppressWarnings(f(x))
    out[bad] <- NA_real_
    out
  }
}
#' @export
sas_fn_sin <- trig(sin, "sin")
#' @export
sas_fn_cos <- trig(cos, "cos")
#' @export
sas_fn_tan <- trig(tan, "tan")
#' @export
sas_fn_arsin <- trig(asin, "arsin", function(x) abs(x) <= 1)
#' @export
sas_fn_arcos <- trig(acos, "arcos", function(x) abs(x) <= 1)
#' @export
sas_fn_atan <- trig(atan, "atan")
#' @export
sas_fn_atan2 <- function(y, x, .at = NULL) atan2(y, x)
#' @export
sas_fn_sinh <- trig(sinh, "sinh")
#' @export
sas_fn_cosh <- trig(cosh, "cosh")
#' @export
sas_fn_tanh <- trig(tanh, "tanh")
#' @export
sas_fn_logbeta <- function(a, b, .at = NULL) lbeta(a, b)

#' @export
sas_fn_constant <- function(name, p = NULL, .at = NULL) {
  ab <- recycle_n(
    tolower(strip_both(as_sas_chr(name))),
    if (is.null(p)) NA_real_ else as.numeric(p)
  )
  vapply(
    seq_along(ab[[1]]),
    function(i) {
      nm <- ab[[1]][i]
      pp <- ab[[2]][i]
      if (nm == "exactint" && !is.null(p) && !is.na(pp)) {
        # EXACTINT(n): largest integer stored exactly in n bytes (3 to 8)
        if (is.na(pp) || pp != trunc(pp) || pp < 2 || pp > 8) {
          # an ERROR is written, the result is missing and the step continues (fn_policy counts the place)
          if (!is.na(pp)) {
            .fn_sink$error(
              "ERROR: The second argument to the CONSTANT function with first argument of EXACTINT must be between 2 and 8."
            )
          }
          return(NA_real_)
        }
        return(2^(8 * pp - 11))
      }
      if (
        !is.null(p) &&
          !is.na(pp) &&
          nm %in%
            c(
              "big",
              "e",
              "euler",
              "logbig",
              "logmaceps",
              "logsmall",
              "maceps",
              "pi",
              "small",
              "sqrtbig",
              "sqrtmaceps",
              "sqrtsmall"
            )
      ) {
        return(NA_real_) # a parameter for another constant: invalid (fn_policy)
      }
      switch(
        nm,
        pi = pi,
        e = exp(1),
        euler = 0.577215664901532860606512,
        big = .Machine$double.xmax,
        logbig = log(.Machine$double.xmax),
        sqrtbig = sqrt(.Machine$double.xmax),
        # LOGSMALL: SAS 9.4 value (hex C0862336F49C3C4F), not log(SMALL)
        small = .Machine$double.xmin,
        logsmall = -708.40183374461219,
        sqrtsmall = sqrt(.Machine$double.xmin),
        maceps = .Machine$double.eps,
        logmaceps = log(.Machine$double.eps),
        sqrtmaceps = sqrt(.Machine$double.eps),
        exactint = 2^53,
        if (nm %in% c("bigrecip", "golden", "logbigrecip", "logsmallrecip", "smallrecip")) {
          abort_unsupported(paste0("CONSTANT('", nm, "')"))
        } else {
          .fn_sink$error(paste0(
            "ERROR: The first argument of the CONSTANT function must be one of the following: BIG, BIGRECIP, E, EULER, ",
            "EXACTINT, GOLDEN, LOGBIG, LOGBIGRECIP, LOGMACEPS, LOGSMALL, LOGSMALLRECIP, MACEPS, PI, SMALL, ",
            "SMALLRECIP, SQRTBIG, SQRTMACEPS, or SQRTSMALL."
          ))
          NA_real_
        }
      )
    },
    0
  )
}

#' @export
sas_fn_probnorm <- function(x, .at = NULL) stats::pnorm(x)
#' @export
sas_fn_probit <- function(p, .at = NULL) {
  out <- stats::qnorm(p)
  out[!is.na(out) & out == 0] <- -0 # PROBIT(0.5) is -0
  out
}
#' @export
sas_fn_probt <- function(x, df, nc = 0, .at = NULL) {
  a <- recycle_n(x, df, nc)
  t <- a[[1]]
  v <- a[[2]]
  d <- a[[3]]
  out <- rep(NA_real_, length(t))
  ok <- which(!is.na(t) & !is.na(v) & !is.na(d) & v > 0)
  # central t through the incomplete beta, all values at once (pnt_cdf())
  i <- ok[d[ok] == 0]
  y <- v[i] / (v[i] + t[i] * t[i])
  iy <- stats::pbeta(y, v[i] / 2, 0.5)
  out[i] <- ifelse(t[i] < 0, 0.5 * iy, 1 - 0.5 * iy)
  # noncentral t: a series or an integral per value
  for (j in ok[d[ok] != 0]) {
    out[j] <- pnt_cdf(t[j], v[j], d[j])
  }
  out
}

# Noncentral t distribution function.  R's pnt() stops at an absolute error of
# about 1e-13 (pt(-40, 100, 5) is 2.3e-13 where the true value is 7.5e-88, and
# pt(-1000, 100, 5) equals pt(-1e6, 1000, 5)), so the function is computed here
# instead.  Following the structure of Boost's non_central_t:
#   t >= 0, nc >= 0:  P = Phi(-nc) + S/2, where S is the noncentral beta
#                     distribution function plus a Poisson-weighted correction
#                     series (no cancellation: every term is positive);
#   t < 0,  nc > 0:   P = E[Phi(t s - nc)] with s = sqrt(chi2_df / df), which is
#                     the small tail; it is integrated in w = log s (Simpson on
#                     a window 50 nats below the mode of the log integrand), so
#                     the s^(df-1) singularity at 0 disappears for df < 1 and
#                     the result keeps its relative accuracy far from 1.
# Every other sign combination follows from P(T <= t; nc) = 1 - P(T <= -t; -nc).
# The accuracy is established for t = -40..40, df = 0.5..1E10 and nc = 0..5.
pnt_cdf <- function(t, v, nc) {
  if (is.na(t) || is.na(v) || is.na(nc) || v <= 0) {
    return(NA_real_)
  }
  if (nc == 0) {
    # Central t through the incomplete beta: R's pt() loses up to ~2000 ulp
    # for large df (pt(-0.5, 10000) for example).
    y <- v / (v + t * t)
    iy <- stats::pbeta(y, v / 2, 0.5)
    return(if (t < 0) 0.5 * iy else 1 - 0.5 * iy)
  }
  if (is.infinite(t)) {
    return(if (t > 0) 1 else 0)
  }
  if (t == 0) {
    return(stats::pnorm(-nc))
  }
  if (t > 0) {
    if (nc > 0) {
      return(pnt_series(t, v, nc))
    }
    return(1 - pnt_tail(-t, v, -nc))
  }
  if (nc > 0) {
    return(pnt_tail(t, v, nc))
  }
  1 - pnt_series(-t, v, -nc)
}

# Noncentral beta distribution function as a Poisson mixture, plus the
# correction series for the t case; both summed in log space.
pnt_series <- function(t, v, d) {
  x <- t^2 / (v + t^2)
  d2 <- d^2 / 2
  k <- 0:ceiling(d2 + 12 * sqrt(d2) + 40)
  # pbeta() reports underflow to -Inf for large v and x close to 1; the term is
  # negligible there, so the warnings are noise.
  linit <- suppressWarnings(
    stats::dpois(k, d2, log = TRUE) +
      stats::pbeta(x, 0.5 + k, v / 2, log.p = TRUE)
  )
  m1 <- max(linit)
  init <- exp(m1) * sum(exp(linit - m1))
  lpois <- k * log(d2) - d2 - lgamma(k + 1.5) + log(d / sqrt(2))
  lterm <- suppressWarnings(lpois + stats::pbeta(x, k + 1, v / 2, log.p = TRUE))
  m2 <- max(lterm)
  s <- exp(m2) * sum(exp(lterm - m2))
  stats::pnorm(-d) + (init + s) / 2
}

# log Phi(z).  R's pnorm(log.p = TRUE) is only absolute-accurate in the log:
# at z = -200 it is off by 1.8e-12, which becomes a relative error of 1.8e-12
# after exp() - enough to spoil the far tail.  The Mills-ratio asymptotic
# series below matches a 256-bit reference to the last bit from about z = -10.
log_pnorm <- function(z) {
  out <- numeric(length(z))
  far <- !is.na(z) & z < -8
  if (any(far)) {
    out[far] <- log_pnorm_neg(-z[far])
  }
  if (any(!far)) {
    out[!far] <- stats::pnorm(z[!far], log.p = TRUE)
  }
  out
}

# log Phi(-x) for x > 0: -x^2/2 - log(x) - log(2*pi)/2 + log(1 - 1/x^2 + 3/x^4 - ...),
# truncated where the terms stop shrinking (the smallest term bounds the error).
log_pnorm_neg <- function(x) {
  x2 <- x * x
  s <- numeric(length(x))
  term <- -1 / x2
  best <- abs(term)
  k <- 1L
  repeat {
    s <- s + term
    k <- k + 1L
    term <- term * (-(2 * k - 1)) / x2
    if (all(abs(term) >= best) || k > 200L) {
      break
    }
    best <- pmin(best, abs(term))
  }
  -x2 / 2 - log(x) - 0.5 * log(2 * pi) + log1p(s)
}

# log Phi(z) - log Phi(z0), for z < z0 < -8: every piece is written as a
# difference of O(1) quantities, because the two logs themselves are large
# (about -200) and their difference computed directly would lose 1e-14.
log_pnorm_diff <- function(dz, zsum, z0) {
  # dz = z - z0, zsum = z + z0, both formed exactly by the caller
  -(dz * zsum) / 2 - log1p(dz / z0) + log1p((mills_corr(z0 + dz) - mills_corr(z0)) / mills_corr(z0))
}

# 1 - 1/x^2 + 3/x^4 - 15/x^6 + ... (the Mills-ratio correction)
mills_corr <- function(x) {
  x2 <- x * x
  s <- 0
  term <- -1 / x2
  best <- abs(term)
  k <- 1L
  repeat {
    s <- s + term
    k <- k + 1L
    term <- term * (-(2 * k - 1)) / x2
    if (abs(term) >= best || k > 200L) {
      break
    }
    best <- min(best, abs(term))
  }
  1 + s
}

# Gauss-Legendre nodes and weights for the composite rule in pnt_tail().
# Generated here (Newton's method on the Legendre polynomials) rather than
# transcribed, so the numbers cannot be mistyped; 16 nodes integrate every
# polynomial of degree 31 exactly, which is enough for a panel that spans a few
# local scales of a smooth integrand.  Top-level so the work is done once when
# the package is built, not on every call.
.pnt_gl <- local({
  n <- 16L
  x <- cos(pi * (seq_len(n) - 0.25) / (n + 0.5)) # asymptotic roots as start values
  for (it in 1:100) {
    p0 <- 1
    p1 <- x
    for (j in 2:n) {
      p2 <- ((2 * j - 1) * x * p1 - (j - 1) * p0) / j
      p0 <- p1
      p1 <- p2
    }
    dx <- p1 / (n * (x * p1 - p0) / (x * x - 1))
    x <- x - dx
    if (max(abs(dx)) < 1e-16) break
  }
  p0 <- 1
  p1 <- x
  for (j in 2:n) {
    p2 <- ((2 * j - 1) * x * p1 - (j - 1) * p0) / j
    p0 <- p1
    p1 <- p2
  }
  dp <- n * (x * p1 - p0) / (x * x - 1)
  list(x = x, w = 2 / ((1 - x * x) * dp * dp))
})
# multiplicative grids used by pnt_tail(): .pnt_m nodes per search round,
# fractions (0..1) for the geometric scan, and doubling factors for the
# search for the point where F(s) = 1
.pnt_m <- 10L
.pnt_w <- (0:(.pnt_m - 1L)) / (.pnt_m - 1L)
.pnt_k <- 0:20

# P(T <= t) for t < 0, d > 0, by parts:
#
#   P = E[Phi(t S - d)] = |t| * Integral_0^inf  F(s) * phi(t s - d) ds,
#   F(s) = P(S <= s) = pgamma(v s^2 / 2, v/2)
#
# The density of S = sqrt(chi2_v / v) needs exp() of a large negative number
# (about -120 at the mode), which quantises the result at ulp(120) ~ 3e-14;
# pgamma() and dnorm() both return small probabilities with full relative
# accuracy, so the by-parts integrand keeps its last bits.
#
# The integrand is a rising factor F(s) times a falling one phi(|t| s + d), so
# it is unimodal, but its scale changes by many orders of magnitude with
# (t, v, d): for large v the chi-square factor turns over inside a window of
# width 1/sqrt(2v) around s = 1, while the normal factor falls off over
# 1/|t|.  A uniform Simpson rule therefore needs ~10^4 nodes (the previous
# version used 12002 and cost 3.5 ms per point), and a uniform Gauss rule
# misses the mode completely - in an earlier version Gauss-Legendre with 120-300
# evenly spaced nodes gave only ~1e-7 relative.  So the panels below are graded
# geometrically *in the distance from the mode*, whose local width is
# min(s/sqrt(v), 1/(|t|(|t| s + d))) (the chi-square and normal curvatures),
# and 16-node Gauss rules on those panels reach machine precision with ~250
# nodes: median 1 ulp, p90 3 ulp, max 14 ulp against a 32001-node Simpson
# reference on tail points where that reference is itself converged (the old
# 12002-node rule was 0-115 ulp away from it).
# Beyond the first s with P(S > s) < 1e-19 the chi-square factor is 1 to double
# precision, so that part is not integrated at all: it is exactly
# Phi(-(|t| s + d)).  That is what removes the long, slowly decaying normal
# tail, whose panels were the accuracy bottleneck of an earlier attempt.  The
# result is at least as accurate as the 12002-node rule, at 0.38 instead of
# 3.5 ms per point.
pnt_tail <- function(t, v, d) {
  at <- abs(t)
  al <- v / 2
  # 1. mode of the integrand, by multiplicative scan + three halvings of the
  #    bracket (the mode can be far too narrow for a fixed grid to hit: for
  #    v = 1e10 it is a corner of width 1e-5 relative)
  # sA solves |t|(|t| s + d) = v/s, i.e. the mode when F is still ~ s^v
  sA <- (sqrt(d * d + 4 * v) - d) / (2 * at)
  a <- min(sA, 1) / 4
  b <- max(sA, 1) * 4
  g <- a * (b / a)^.pnt_w
  fv <- at * stats::pgamma(v * g * g / 2, al) * stats::dnorm(t * g - d)
  for (st in 1:3) {
    i <- which.max(fv)
    a <- g[max(1, i - 1L)]
    b <- g[min(.pnt_m, i + 1L)]
    g <- a * (b / a)^.pnt_w
    fv <- at * stats::pgamma(v * g * g / 2, al) * stats::dnorm(t * g - d)
  }
  sp <- g[which.max(fv)]
  if (!is.finite(sp) || sp <= 0) {
    return(0)
  }
  # 2. local width of the mode in s, converted to the u = sqrt(s) variable:
  #    min(chi-square curvature, normal curvature)
  ws <- min(sp / sqrt(v), 1 / (at * (at * sp + d)))
  us <- sqrt(sp)
  wu <- ws / (2 * us)
  if (!is.finite(wu) || wu <= 0) {
    wu <- us / 64
  }
  # 3. where F(s) = 1 to double precision: above it the integrand is exactly
  #    |t| phi(|t| s + d), and that tail is Phi(-(|t| s + d)) in closed form
  sc <- sp * 2^.pnt_k
  up <- stats::pgamma(al * sc * sc, al, lower.tail = FALSE)
  hit <- which(up < 1e-19 | at * sc + d > 40)
  sb <- if (length(hit)) sc[hit[1L]] else Inf
  pright <- if (is.infinite(sb)) 0 else stats::pnorm(-(at * sb + d))
  ub <- if (is.infinite(sb)) sqrt(max(0, (40 - d) / at)) else sqrt(sb)
  if (!is.finite(ub) || ub <= 0) {
    return(pright)
  }
  # 4. panels: geometric in the distance from the mode on both sides (ratio 2
  #    near the mode, 4 further out, where the integrand is a plain normal tail)
  off <- c(2^(-2:6), 2^6 * 4^(1:16))
  b <- sort(unique(c(0, us - wu * off, us, us + wu * off, ub)))
  b <- b[b >= 0 & b <= ub]
  if (length(b) < 2L) {
    return(pright)
  }
  # The leftmost panel touches s = 0, where F(s) ~ s^v; in u that is the
  # algebraic u^(2v+1), which a fixed-order Gauss rule cannot integrate to
  # machine precision when v is small (one panel left ~1e-12 relative error at
  # v ~ 1).  Subdividing that panel geometrically removes it - the panels that
  # no longer touch 0 are analytic - but the region is empty (F = 0) whenever v
  # is large, so it is only subdivided when the integrand there is visible.
  X <- b[2L]
  gX <- at * stats::pgamma(v * X^4 / 2, al) * stats::dnorm(t * X^2 - d)
  if (gX > 1e-18 * max(fv)) {
    b <- sort(unique(c(b, X / 2^(1:6))))
    b <- b[b >= 0 & b <= ub]
  }
  # substitute s = u^2: for v < 2 the integrand behaves like s^v at 0, which
  # becomes u^(2v+1) and is smooth there.  One pgamma/dnorm call for all nodes
  # (about 6x faster than a vapply loop, with identical results).
  mid <- (b[-1L] + b[-length(b)]) / 2
  hw <- (b[-1L] - b[-length(b)]) / 2
  u <- as.vector(outer(hw, .pnt_gl$x) + mid)
  s <- u * u
  gv <- at * stats::pgamma(v * s * s / 2, al) * stats::dnorm(t * s - d) * 2 * u
  pright + sum(as.vector(outer(hw, .pnt_gl$w)) * gv)
}
#' @export
sas_fn_probchi <- function(x, df, nc = 0, .at = NULL) stats::pchisq(x, df, nc)
#' @export
sas_fn_probf <- function(x, n, d, nc = 0, .at = NULL) {
  a <- recycle_n(x, n, d, nc)
  len <- length(a[[1]])
  out <- numeric(len)
  if (!len) {
    return(out)
  }
  ncv <- a[[4]]
  non <- !is.na(ncv) & ncv > 0
  # central (and missing) noncentrality: R's pf() on all values at once; its
  # "NaNs produced" warning is given once per value, as for one call per value
  i <- which(!non)
  nan_rows <- integer()
  if (length(i)) {
    args <- lapply(a, `[`, i)
    out[i] <- withCallingHandlers(
      stats::pf(args[[1]], args[[2]], args[[3]], args[[4]]),
      warning = function(w) {
        if (identical(conditionMessage(w), "NaNs produced")) {
          invokeRestart("muffleWarning")
        }
      }
    )
    nan_rows <- i[is.nan(out[i]) & !Reduce(`|`, lapply(args, is.na))]
  }
  # noncentral: the series per value; the first value that fails stops the call
  cnd <- NULL
  stop_at <- len + 1L
  for (j in which(non)) {
    r <- tryCatch(pnf_series(a[[1]][j], a[[2]][j], a[[3]][j], ncv[j]), error = function(e) e)
    if (inherits(r, "error")) {
      cnd <- r
      stop_at <- j
      break
    }
    out[j] <- r
  }
  for (j in nan_rows[nan_rows < stop_at]) {
    warning("NaNs produced", call. = FALSE)
  }
  if (!is.null(cnd)) {
    stop(cnd)
  }
  out
}
# Noncentral F distribution function as the Poisson mixture of regularized
# incomplete beta functions, summed outwards from the largest Poisson weight
# (R's pnbeta() stops at an absolute error of 1e-9).
pnf_series <- function(x, n, d, nc) {
  if (anyNA(c(x, n, d, nc)) || n <= 0 || d <= 0 || nc < 0) {
    return(NA_real_)
  }
  if (x <= 0) {
    return(0)
  }
  y <- n * x / (n * x + d)
  lam <- nc / 2
  # the series walks outwards from the Poisson mode one term at a time: for a
  # mode beyond 1e6 (or j + 1 == j) it cannot be summed term by term
  if (lam > 1e6) {
    abort_unsupported("noncentral F distribution with a noncentrality above 2e6")
  }
  term <- function(j) {
    exp(stats::dpois(j, lam, log = TRUE) + stats::pbeta(y, n / 2 + j, d / 2, log.p = TRUE))
  }
  j0 <- floor(lam)
  tot <- term(j0)
  # `<=`: when every term underflows to 0 the sum stays 0 and `<` never holds
  j <- j0 + 1
  repeat {
    t <- term(j)
    tot <- tot + t
    if (t <= 1e-20 * tot && stats::dpois(j, lam) < 1e-20) {
      break
    }
    j <- j + 1
    if (j - j0 > 1e7) {
      abort_unsupported(
        "noncentral F distribution: the series does not converge for these arguments"
      )
    }
  }
  j <- j0 - 1
  while (j >= 0) {
    t <- term(j)
    tot <- tot + t
    if (t <= 1e-20 * tot) {
      break
    }
    j <- j - 1
  }
  min(tot, 1)
}

qnf_series <- function(p, n, d, nc) {
  if (anyNA(c(p, n, d, nc)) || p < 0 || p > 1) {
    return(NA_real_)
  }
  if (p == 0) {
    return(0)
  }
  if (p == 1) {
    return(Inf)
  }
  x0 <- suppressWarnings(stats::qf(p, n, d, nc))
  lo <- x0 * (1 - 1e-6)
  hi <- x0 * (1 + 1e-6)
  # bracket the quantile; each side gets at most 2100 halvings / doublings
  # (the double range), after that the arguments are outside what is implemented
  for (k in 0:2100) {
    if (k == 2100) {
      abort_unsupported("noncentral F quantile: no bracket found for these arguments")
    }
    if (!(pnf_series(lo, n, d, nc) > p)) {
      break
    }
    lo <- lo / 2
  }
  for (k in 0:2100) {
    if (k == 2100 || !is.finite(hi)) {
      abort_unsupported("noncentral F quantile: no bracket found for these arguments")
    }
    if (!(pnf_series(hi, n, d, nc) < p)) {
      break
    }
    hi <- hi * 2
  }
  for (k in 1:200) {
    mid <- (lo + hi) / 2
    if (mid <= lo || mid >= hi) {
      break
    }
    if (pnf_series(mid, n, d, nc) < p) lo <- mid else hi <- mid
  }
  (lo + hi) / 2
}
#' @export
sas_fn_tinv <- function(p, df, nc = 0, .at = NULL) stats::qt(p, df, nc)
#' @export
sas_fn_cinv <- function(p, df, nc = 0, .at = NULL) stats::qchisq(p, df, nc)
# The arguments for which the FINV quantile is known to be a value: FINV
# gives a missing value ("Invalid argument") in parts of the far lower tail,
# for small degrees of freedom and for p from 0.999999 on; the lower-tail
# limit depends on all arguments. Outside these bounds the result
# is not determined; finv_impl() gives NaN there, so that the call fails loud
# also with sasonr.strict = FALSE.
finv_known <- function(p, n, d, nc) {
  nc[is.na(nc)] <- 0
  is.na(p) |
    is.na(n) |
    is.na(d) |
    (p >= 1e-9 & p < 0.999999 & n >= 0.5 & n <= 1e5 & d >= 1 & d <= 1e6 & nc <= 500)
}
#' @export
sas_fn_finv <- function(p, n, d, nc = 0, .at = NULL) {
  a <- recycle_n(p, n, d, nc)
  out <- rep(NaN, length(a[[1]]))
  if (!length(out)) {
    return(numeric())
  }
  nn <- a[[2]]
  dd <- a[[3]]
  ncv <- a[[4]]
  # missing or invalid arguments: NaN
  ok <- !(Reduce(`|`, lapply(a, is.na)) | nn <= 0 | dd <= 0 | ncv < 0)
  # arguments where the result is not known: NaN (see finv_known())
  ok <- ok & finv_known(a[[1]], nn, dd, ncv)
  i <- which(ok & ncv == 0)
  out[i] <- suppressWarnings(stats::qf(a[[1]][i], nn[i], dd[i], ncv[i]))
  # noncentral: the quantile of the series per value
  for (j in which(ok & ncv > 0)) {
    out[j] <- qnf_series(a[[1]][j], nn[j], dd[j], ncv[j])
  }
  out
}
#' @export
sas_fn_probbnml <- function(p, n, m, .at = NULL) stats::pbinom(m, n, p)
#' @export
sas_fn_poisson <- function(m, n, .at = NULL) stats::ppois(n, m)

# the distribution names (prefixes of these are not decided here: fail loud)
sas_dist_names <- c(
  "bernoulli",
  "beta",
  "binomial",
  "cauchy",
  "chisquare",
  "exponential",
  "f",
  "gamma",
  "gaussian",
  "geometric",
  "genpoisson",
  "hypergeometric",
  "igauss",
  "laplace",
  "logistic",
  "lognormal",
  "negb",
  "negbinomial",
  "normal",
  "pareto",
  "poisson",
  "t",
  "tweedie",
  "uniform",
  "wald",
  "weibull"
)
sas_dist_known <- function(d) {
  nzchar(d) && any(startsWith(sas_dist_names, d) | startsWith(d, sas_dist_names))
}

# Break a log message into lines of at most LINESIZE columns at blanks (SAS
# continues on lines indented by `indent`, the width of the message prefix).
# Each word but the last is written with the blank after it, so a line that
# goes on holds at most LINESIZE - 1 columns of text; the last word may end
# in column LINESIZE.
log_wrap <- function(text, indent = 6L, ls = rt_linesize()) {
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  n <- length(words)
  lines <- character()
  cur <- ""
  for (k in seq_len(n)) {
    w <- words[k]
    cand <- if (nzchar(cur)) paste(cur, w) else w
    if (nchar(cand) + (k < n) > ls && nzchar(cur)) {
      lines <- c(lines, cur)
      cur <- paste0(strrep(" ", indent), w)
    } else {
      cur <- cand
    }
  }
  c(lines, cur)
}

dist_fun <- function(kind, dist, x, args) {
  d <- tolower(strip_both(dist))
  a <- function(k, default) if (length(args) >= k) args[[k]] else default
  nc <- function(k) if (length(args) >= k) args[[k]] else NULL
  # a normal standard deviation (or another scale) that is not positive is invalid
  pos <- function(v) if (is.null(v)) v else ifelse(!is.na(v) & v <= 0, NaN, v)
  f <- switch(
    d,
    normal = ,
    gauss = ,
    gaussian = list(
      p = stats::pnorm,
      d = stats::dnorm,
      q = stats::qnorm,
      a = list(a(1, 0), pos(a(2, 1)))
    ),
    t = list(p = stats::pt, d = stats::dt, q = stats::qt, a = list(a(1, NULL), nc(2))),
    chisq = ,
    chisquare = list(
      p = stats::pchisq,
      d = stats::dchisq,
      q = stats::qchisq,
      a = list(a(1, NULL), nc(2))
    ),
    f = list(p = stats::pf, d = stats::df, q = stats::qf, a = list(a(1, NULL), a(2, NULL), nc(3))),
    binomial = ,
    binom = list(
      p = stats::pbinom,
      d = stats::dbinom,
      q = stats::qbinom,
      a = list(a(2, NULL), a(1, NULL)),
      discrete = TRUE
    ),
    poisson = list(
      p = stats::ppois,
      d = stats::dpois,
      q = stats::qpois,
      a = list(a(1, NULL)),
      discrete = TRUE
    ),
    uniform = list(
      p = stats::punif,
      d = stats::dunif,
      q = stats::qunif,
      a = list(a(1, 0), a(2, 1))
    ),
    exponential = ,
    expo = list(p = stats::pexp, d = stats::dexp, q = stats::qexp, a = list(1 / pos(a(1, 1)))),
    beta = list(
      p = stats::pbeta,
      d = stats::dbeta,
      q = stats::qbeta,
      a = list(a(1, NULL), a(2, NULL))
    ),
    gamma = list(
      p = stats::pgamma,
      d = stats::dgamma,
      q = stats::qgamma,
      a = list(a(1, NULL), 1 / pos(a(2, 1)))
    ),
    lognormal = list(
      p = stats::plnorm,
      d = stats::dlnorm,
      q = stats::qlnorm,
      a = list(a(1, 0), pos(a(2, 1)))
    ),
    if (sas_dist_known(d)) {
      abort_unsupported(paste0("distribution '", dist, "'"))
    } else {
      list(blank = TRUE)
    }
  )
  if (isTRUE(f$blank)) {
    # not a SAS distribution: ERROR, missing result (the step continues; fn_policy counts the place)
    .fn_sink$error(log_wrap(
      sprintf(
        paste0(
          "ERROR: The first argument of the %s function must be a character string with a value of ",
          "BERNOULLI, BETA, BINOMIAL, CAUCHY, CHISQUARE, EXPONENTIAL, F, GAMMA, GAUSSIAN, GEOMETRIC, ",
          "GENPOISSON, HYPERGEOMETRIC, IGAUSS, LAPLACE, LOGISTIC, LOGNORMAL, NEGB, NORMAL, PARETO, ",
          "POISSON, T, TWEEDIE, UNIFORM, WALD, or WEIBULL."
        ),
        toupper(kind)
      ),
      indent = 7L
    ))
    return(rep(NaN, length(x)))
  }
  if (kind == "quantile" && d %in% c("t") && any(!is.na(x) & x == 0.5)) {
    abort_unsupported("QUANTILE('T', 0.5, ...) (not supported)")
  }
  fa <- Filter(Negate(is.null), f$a)
  # log(0) is written as -SQRT(BIG) in LOGPDF/LOGCDF/LOGSDF
  logz <- function(v) ifelse(!is.na(v) & v == -Inf, -sqrt(.Machine$double.xmax), v)
  out <- suppressWarnings(switch(
    kind,
    cdf = rlang::exec(f$p, x, !!!fa),
    sdf = rlang::exec(f$p, x, !!!fa, lower.tail = FALSE),
    pdf = rlang::exec(f$d, x, !!!fa),
    quantile = rlang::exec(f$q, x, !!!fa),
    logpdf = logz(rlang::exec(f$d, x, !!!fa, log = TRUE)),
    logcdf = logz(rlang::exec(f$p, x, !!!fa, log.p = TRUE)),
    logsdf = logz(rlang::exec(f$p, x, !!!fa, lower.tail = FALSE, log.p = TRUE))
  ))
  # discrete distributions: p = 0 and p = 1 are valid quantiles; continuous ones: invalid
  if (kind == "quantile" && !isTRUE(f$discrete)) {
    out[!is.na(x) & (x <= 0 | x >= 1)] <- NaN
  }
  out
}

# dist_fun() row by row of the distribution name: one call for each name the
# rows hold (one call when every row names the same distribution); a missing
# name gives a missing result.
dist_rows <- function(kind, dist, x, args) {
  if (length(dist) <= 1L || length(unique(dist)) == 1L) {
    if (length(dist) && !is.na(dist[1])) {
      return(dist_fun(kind, dist[1], x, args))
    }
  }
  n <- if (length(dist) && length(x)) max(length(dist), length(x), lengths(args)) else 0L
  out <- rep(NA_real_, n)
  key <- rep_len(tolower(strip_both(dist)), n)
  x <- rep_len(x, n)
  args <- lapply(args, function(a) if (length(a) <= 1L) a else rep_len(a, n))
  for (u in unique(key[!is.na(key)])) {
    i <- which(key == u)
    sub <- lapply(args, function(a) if (length(a) <= 1L) a else a[i])
    out[i] <- dist_fun(kind, rep_len(dist, n)[i[1]], x[i], sub)
  }
  out
}
#' @export
sas_fn_cdf <- function(dist, x, ..., .at = NULL) dist_rows("cdf", dist, x, list(...))
#' @export
sas_fn_sdf <- function(dist, x, ..., .at = NULL) dist_rows("sdf", dist, x, list(...))
#' @export
sas_fn_pdf <- function(dist, x, ..., .at = NULL) dist_rows("pdf", dist, x, list(...))
#' @export
sas_fn_quantile <- function(dist, x, ..., .at = NULL) dist_rows("quantile", dist, x, list(...))
#' @export
sas_fn_logpdf <- function(dist, x, ..., .at = NULL) dist_rows("logpdf", dist, x, list(...))
#' @export
sas_fn_logcdf <- function(dist, x, ..., .at = NULL) dist_rows("logcdf", dist, x, list(...))
#' @export
sas_fn_logsdf <- function(dist, x, ..., .at = NULL) dist_rows("logsdf", dist, x, list(...))

# Dates and times -----------------------------------------------------------------

#' @export
sas_fn_dhms <- function(d, h, m, s, .at = NULL) d * 86400 + h * 3600 + m * 60 + s
#' @export
sas_fn_datetime <- function(.at = NULL) {
  as.numeric(difftime(Sys.time(), as.POSIXct("1960-01-01", tz = "UTC"), units = "secs")) +
    as.numeric(format(Sys.time(), "%z")) / 100 * 3600
}
#' @export
sas_fn_time <- function(.at = NULL) {
  lt <- as.POSIXlt(Sys.time())
  lt$hour * 3600 + lt$min * 60 + floor(lt$sec)
}

#' @export
sas_fn_juldate <- function(x, .at = NULL) {
  p <- civil(x)
  # yyddd for years in the YEARCUTOFF window (1940-2039), else yyyyddd
  out <- ifelse(p$y >= 1940 & p$y < 2040, (p$y %% 100) * 1000 + p$yday, p$y * 1000 + p$yday)
  out[is.na(x)] <- NA_real_
  as.numeric(out)
}
#' @export
sas_fn_juldate7 <- function(x, .at = NULL) {
  p <- civil(x)
  out <- p$y * 1000 + p$yday
  out[is.na(x)] <- NA_real_
  as.numeric(out)
}
#' @export
sas_fn_datejul <- function(j, .at = NULL) {
  y <- floor(j / 1000)
  y <- ifelse(y < 100, ifelse(y < 40, 2000 + y, 1900 + y), y)
  from_ymd(y, 1, 1) + (j %% 1000) - 1
}

#' @export
sas_fn_week <- function(x, desc = "u", .at = NULL) {
  d <- tolower(substr(strip_both(desc), 1L, 1L))
  a <- recycle_n(x, d)
  v <- a[[1]]
  dd <- a[[2]]
  out <- rep(NA_real_, length(v))
  ok <- which(!is.na(v) & abs(v) <= 7e6)
  if (!length(ok)) {
    return(out)
  }
  v <- v[ok]
  # a missing descriptor gives a missing result (fn_policy)
  dd <- dd[ok]
  p <- civil(v)
  jan1 <- from_ymd(p$y, 1, 1)
  wd1 <- civil(jan1)$wday # 1 = Sunday
  # U: weeks starting on Sunday, W: on Monday (week 0 before the first one)
  first_sun <- jan1 + (8 - wd1) %% 7
  first_mon <- jan1 + (9 - wd1) %% 7
  wu <- ifelse(v < first_sun, 0, floor((v - first_sun) / 7) + 1)
  ww <- ifelse(v < first_mon, 0, floor((v - first_mon) / 7) + 1)
  # V: ISO 8601 week number
  wd <- (p$wday + 5) %% 7 + 1 # Monday = 1
  thu <- v - wd + 4
  y <- civil(thu)$y
  wv <- floor((thu - from_ymd(y, 1, 1)) / 7) + 1
  out[ok] <- ifelse(dd == "u", wu, ifelse(dd == "w", ww, wv))
  out
}

# Day-count bases of DATDIF and YRDIF (dates are truncated to integers).
# 30/360: a start on the last day of February or on the 31st counts as the
# 30th; an end on the 31st counts as the 30th when the start is the 30th or 31st.
day_count <- function(a, b, basis) {
  if (basis %in% c("ACT/ACT", "ACTUAL", "ACT/360", "ACT/365")) {
    return(b - a)
  }
  if (basis %in% c("30/360", "360")) {
    pa <- civil(a)
    pb <- civil(b)
    last_feb <- pa$m == 2 & pa$d == days_in_month(pa$y, rep_len(2, length(pa$y)))
    d1 <- ifelse(last_feb, 30, pmin(pa$d, 30))
    d2 <- ifelse(pb$d == 31 & d1 >= 30, 30, pb$d)
    return((pb$y - pa$y) * 360 + (pb$m - pa$m) * 30 + (d2 - d1))
  }
  NA_real_
}

#' @export
sas_fn_datdif <- function(start, end, basis = "ACT/ACT", .at = NULL) {
  a <- recycle_n(start, end, basis)
  out <- rep(NA_real_, length(a[[1]]))
  ok <- !is.na(a[[1]]) & !is.na(a[[2]])
  bs <- toupper(strip_both(a[[3]]))
  # one day count per distinct basis
  for (b in unique(bs[ok])) {
    i <- which(ok & bs %in% b)
    out[i] <- rep_len(day_count(floor(a[[1]][i]), floor(a[[2]][i]), b), length(i))
  }
  out
}

# day of the year in a 365-day calendar (29 February counts as 28 February)
doy365 <- function(p) {
  c(0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334)[p$m] +
    pmin(p$d, ifelse(p$m == 2, 28, 31))
}

# Number of days before SAS day `x` that fall in 366-day years, counted from
# 1 January of year 1 of the proleptic calendar (only differences are used).
# Years divisible by 4000 are not leap years, as in from_ymd().
leap_days_before <- function(x) {
  y <- civil(x)$y
  t <- y - 1
  nleap <- floor(t / 4) - floor(t / 100) + floor(t / 400) - floor(t / 4000)
  leap <- (y %% 4 == 0 & y %% 100 != 0) | (y %% 400 == 0 & y %% 4000 != 0)
  366 * nleap + ifelse(leap, x - from_ymd(y, 1, 1), 0)
}

#' @export
sas_fn_yrdif <- function(start, end, basis = "AGE", .whole = FALSE, .at = NULL) {
  a <- recycle_n(start, end, basis)
  out <- rep(NA_real_, length(a[[1]]))
  ok <- which(!is.na(a[[1]]) & !is.na(a[[2]]))
  if (!length(ok)) {
    return(out)
  }
  sa <- floor(a[[1]][ok])
  sb <- floor(a[[2]][ok])
  bs <- toupper(strip_both(a[[3]][ok]))
  res <- rep(NA_real_, length(ok))
  # the first row whose value is not supported stops the call: 1 a missing
  # basis, 2 AGE
  err <- integer(length(ok))
  err[is.na(bs)] <- 1L
  sgn <- ifelse(sb < sa, -1, 1)
  lo <- pmin(sa, sb)
  hi <- pmax(sa, sb)
  i <- which(bs %in% "AGE")
  if (length(i)) {
    # whole years plus the remaining days in a 365-day year; the last bits
    # of a fractional age are not exact, so only whole years are in the
    # supported domain
    pa <- civil(lo[i])
    pb <- civil(hi[i])
    da <- doy365(pa)
    db <- doy365(pb)
    yrs <- pb$y - pa$y - as.numeric(db < da)
    d <- (db - da) %% 365
    if (!isTRUE(.whole)) {
      err[i[d != 0]] <- 2L
      res[i] <- sgn[i] * (yrs + d / 365)
    } else {
      # inside FLOOR, INT or CEIL: a fraction d/365 (d > 0) is at least 1/365
      # away from an integer, far more than the error of its last bits, so
      # these give on the age what they give on a stand-in with the same sign
      # and whole part (n + 0.5 for a fraction), signed zeros included
      res[i] <- sgn[i] * (yrs + 0.5 * (d > 0))
    }
  }
  i <- which(bs %in% c("30/360", "360"))
  res[i] <- day_count(sa[i], sb[i], "30/360") / 360
  i <- which(bs %in% "ACT/360")
  res[i] <- (sb[i] - sa[i]) / 360
  i <- which(bs %in% "ACT/365")
  res[i] <- (sb[i] - sa[i]) / 365
  i <- which(bs %in% c("ACT/ACT", "ACTUAL"))
  if (length(i)) {
    # days in 366-day years / 366 + days in 365-day years / 365, in this
    # order of summation
    d366 <- leap_days_before(hi[i]) - leap_days_before(lo[i])
    d365 <- (hi[i] - lo[i]) - d366
    res[i] <- sgn[i] * (d365 / 365 + d366 / 366)
  }
  e <- which(err > 0L)
  if (length(e)) {
    switch(
      err[e[1L]],
      stop("missing value where TRUE/FALSE needed", call. = FALSE),
      abort_unsupported(
        "YRDIF with basis 'AGE' for dates that are not a whole number of years apart (the last bits of the fraction are not exact)"
      )
    )
  }
  out[ok] <- res
  out
}

# Intervals for INTCK / INTNX ----------------------------------------------------

# Parse an interval name: list(base, mult, shift, dt) where dt marks datetime
# (and time) intervals.
parse_interval <- function(x) {
  s <- tolower(strip_both(x))
  shift <- 1
  if (grepl(".", s, fixed = TRUE)) {
    shift <- as.numeric(sub("^.*\\.", "", s))
    s <- sub("\\..*$", "", s)
  }
  sp <- split_trailing_digits(s)
  base <- sp$base
  mult <- if (is.na(sp$width)) 1 else sp$width
  dt <- FALSE
  if (startsWith(base, "dt") && base != "dtday" || base == "dtday") {
    dt <- TRUE
    base <- substring(base, 3L)
  }
  if (base %in% c("hour", "minute", "second")) {
    dt <- TRUE
  }
  ok <- c(
    "day",
    "week",
    "weekday",
    "tenday",
    "semimonth",
    "month",
    "qtr",
    "semiyear",
    "year",
    "hour",
    "minute",
    "second"
  )
  if (!base %in% ok || is.na(mult) || mult < 1 || is.na(shift)) {
    return(NULL)
  }
  list(base = base, mult = mult, shift = shift, dt = dt)
}

# intervals supported only in their plain form, with the default INTCK method
# and the default INTNX alignment
interval_narrow <- c("weekday", "tenday", "semimonth")

interval_or_fail <- function(x, fname, .at) {
  iv <- parse_interval(x)
  nm <- sub("[0-9.]+$", "", tolower(strip_both(x)))
  if (
    is.null(iv) &&
      nm %in%
        c(
          "weekv",
          "yearv",
          "r445yr",
          "r454yr",
          "r544yr",
          "r445qtr",
          "r454qtr",
          "r544qtr",
          "r445mon",
          "r454mon",
          "r544mon",
          "week1",
          "dtweekv",
          "dtyearv"
        )
  ) {
    abort_unsupported(paste0(toupper(fname), " interval '", strip_both(x), "'"))
  }
  # WEEKDAYdaysW (weekend days, e.g. WEEKDAY17W) is a valid SAS interval: not
  # implemented, so never "invalid"
  if (is.null(iv) && grepl("^(dt)?weekday[0-9]*w([0-9.]*)$", tolower(strip_both(x)))) {
    abort_unsupported(paste0(toupper(fname), " interval '", strip_both(x), "' (weekend days)"))
  }
  if (is.null(iv)) {
    return(NULL)
  }
  # WEEKDAY / TENDAY / SEMIMONTH: only the plain date interval is supported;
  # multipliers, shift indexes and the DT forms fail loud
  if (iv$base %in% interval_narrow && (iv$mult != 1 || iv$shift != 1 || iv$dt)) {
    abort_unsupported(paste0(
      toupper(fname),
      " interval '",
      strip_both(x),
      "' (multiplier, shift index or DT form)"
    ))
  }
  # the shift index of YEAR/SEMIYEAR/QTR is in months and of WEEKn (n > 1) in weeks
  if (
    iv$shift != 1 &&
      (iv$base %in% c("year", "semiyear", "qtr") || (iv$base == "week" && iv$mult > 1))
  ) {
    abort_unsupported(paste0(toupper(fname), " interval '", strip_both(x), "' (shift index)"))
  }
  if (iv$base == "week") {
    # WEEK.d: weeks start on weekday d (1 = Sunday); the shift is in days
    iv$wshift <- iv$shift - 1
    iv$shift <- 1
  }
  iv
}

# SAS date values run from 1 January 1582 to 31 December 20000.
date_in_range <- function(v, iv) {
  lo <- -138061
  hi <- 6589335
  ok <- if (iv$dt) v >= lo * 86400 & v < (hi + 1) * 86400 else v >= lo & v <= hi
  isTRUE(ok)
}

# Index of the interval containing value v (calendar-based, before the multiplier).
interval_index <- function(v, iv) {
  if (iv$base %in% c("hour", "minute", "second")) {
    sec <- switch(iv$base, hour = 3600, minute = 60, second = 1)
    return(floor(v / sec))
  }
  d <- if (iv$dt) floor(v / 86400) else floor(v)
  switch(
    iv$base,
    day = d,
    week = floor((d + 5 - (iv$wshift %||% 0)) / 7), # weeks start on Sunday; 1960-01-01 was a Friday
    month = {
      p <- civil_ymd(d)
      (p$y - 1960) * 12 + p$m - 1
    },
    qtr = {
      p <- civil_ymd(d)
      (p$y - 1960) * 4 + (p$m - 1) %/% 3
    },
    semiyear = {
      p <- civil_ymd(d)
      (p$y - 1960) * 2 + (p$m - 1) %/% 6
    },
    semimonth = {
      # two blocks per month: days 1-15 and 16-end
      p <- civil_ymd(d)
      (p$y - 1960) * 24 + (p$m - 1) * 2 + (p$d > 15)
    },
    tenday = {
      # three blocks per month: days 1-10, 11-20, 21-end
      p <- civil_ymd(d)
      (p$y - 1960) * 36 + (p$m - 1) * 3 + pmin(p$d - 1, 20) %/% 10
    },
    year = civil_ymd(d)$y - 1960
  )
}

# First value (date or datetime) of interval index k.
interval_start <- function(k, iv) {
  if (iv$base %in% c("hour", "minute", "second")) {
    return(k * switch(iv$base, hour = 3600, minute = 60, second = 1))
  }
  d <- switch(
    iv$base,
    day = k,
    week = k * 7 - 5 + (iv$wshift %||% 0),
    month = from_ymd(1960 + k %/% 12, k %% 12 + 1, 1),
    qtr = from_ymd(1960 + k %/% 4, (k %% 4) * 3 + 1, 1),
    semiyear = from_ymd(1960 + k %/% 2, (k %% 2) * 6 + 1, 1),
    semimonth = from_ymd(1960 + k %/% 24, (k %% 24) %/% 2 + 1, ifelse(k %% 2 == 0, 1, 16)),
    tenday = from_ymd(1960 + k %/% 36, (k %% 36) %/% 3 + 1, ((k %% 3) * 10) + 1),
    year = from_ymd(1960 + k, 1, 1)
  )
  if (iv$dt) d * 86400 else d
}

# Multiplier / shift: group base intervals into blocks of `mult` starting at `shift`.
block_index <- function(k, iv) floor((k - (iv$shift - 1)) / iv$mult)
block_first <- function(b, iv) b * iv$mult + (iv$shift - 1)

# WEEKDAY is a shift interval: it has no calendar blocks, it counts weekdays.
# Day 0 (1960-01-01) was a Friday, so (d + 5) %% 7 is 0 = Sunday ... 6 = Saturday.
date_dow <- function(d) (d + 5) %% 7

weekdays_inclusive <- function(from, to) {
  n <- to - from + 1
  cnt <- (n %/% 7) * 5
  rem <- n %% 7
  for (j in 1:6) {
    wd <- date_dow(from + j - 1L)
    cnt <- cnt + (j <= rem & wd >= 1 & wd <= 5)
  }
  cnt
}

# Number of weekdays in (a, b], negative when b < a (vectors).
weekday_intck <- function(a, b) {
  ifelse(a == b, 0, ifelse(a < b, weekdays_inclusive(a + 1, b), -weekdays_inclusive(b + 1, a)))
}

# Move `n` weekdays from date d (vectors).  A weekend d steps to the next
# (n > 0) or previous (n < 0) weekday on the first step; n = 0 keeps a
# weekday (on a weekend: not supported, NA here, see weekday_zero_weekend()).
weekday_shift <- function(d, n) {
  wd <- date_dow(d) # 0 Sun ... 6 Sat
  up_first <- d + ifelse(wd == 5L, 3, ifelse(wd == 6L, 2, 1))
  r <- n - 1
  up <- ifelse(r == 0, up_first, up_first + r + 2 * ((r + date_dow(up_first) - 1) %/% 5))
  down_first <- d - ifelse(wd == 1L, 3, ifelse(wd == 0L, 2, 1))
  r2 <- -n - 1
  down <- ifelse(
    r2 == 0,
    down_first,
    down_first - (r2 + 2 * ((r2 + (5 - date_dow(down_first))) %/% 5))
  )
  ifelse(n > 0, up, ifelse(n == 0, ifelse(wd >= 1L & wd <= 5L, d, NA_real_), down))
}

weekday_zero_weekend <- function(d, n) {
  wd <- date_dow(d)
  n == 0 & !(wd >= 1L & wd <= 5L)
}

# SAS date values run from 1 January 1582 to 31 December 20000 (vectors; NA
# for a missing value).
date_in_range_vec <- function(v, iv) {
  lo <- -138061
  hi <- 6589335
  if (iv$dt) v >= lo * 86400 & v < (hi + 1) * 86400 else v >= lo & v <= hi
}

# INTNX of a calendar interval (not WEEKDAY) for vectors of start values,
# whole increments and alignments ("b", "m", "e", "s"): the block arithmetic.
# list(value, first) with `first` the first value of the target block.
intnx_core <- function(iv, s, k, al) {
  blk <- block_index(interval_index(s, iv), iv) + k
  first <- interval_start(block_first(blk, iv), iv)
  last <- interval_start(block_first(blk + 1, iv), iv) - 1
  out <- first
  e <- al == "e"
  out[e] <- last[e]
  m <- al == "m"
  out[m] <- floor((first[m] + last[m]) / 2)
  sm <- al == "s"
  if (any(sm)) {
    out[sm] <- intnx_same_vec(s[sm], first[sm], iv)
  }
  list(value = out, first = first)
}

# Alignment S: the same position in the target interval.
intnx_same_vec <- function(s, first, iv) {
  if (iv$base %in% c("day", "hour", "minute", "second")) {
    return(first + (s - interval_start(interval_index(s, iv), iv)))
  }
  if (iv$base == "week") {
    st <- interval_start(interval_index(s, iv), iv)
    return(
      first +
        (floor(if (iv$dt) s / 86400 else s) - floor(if (iv$dt) st / 86400 else st)) *
          (if (iv$dt) 86400 else 1)
    )
  }
  d0 <- if (iv$dt) floor(s / 86400) else floor(s)
  p0 <- civil(d0)
  f0 <- if (iv$dt) floor(first / 86400) else first
  pf <- civil(f0)
  startblk <- interval_start(block_first(block_index(interval_index(s, iv), iv), iv), iv)
  ps <- civil(if (iv$dt) floor(startblk / 86400) else startblk)
  mon_off <- (p0$y - ps$y) * 12 + (p0$m - ps$m)
  ty <- pf$y + (pf$m - 1 + mon_off) %/% 12
  tm <- (pf$m - 1 + mon_off) %% 12 + 1
  dim <- days_in_month(ty, tm)
  out <- from_ymd(ty, tm, pmin(p0$d, dim))
  if (iv$dt) out * 86400 + (s - floor(s / 86400) * 86400) else out
}

# The interval of every row, read once per distinct interval name: list(iv,
# cond) per row group, with `cond` the condition interval_or_fail() signals
# (not supported, or an R error), to be signalled at the first row that reads
# it.  `g`: the group of each row.
interval_groups <- function(ivt, fname, .at) {
  u <- unique(ivt)
  ivs <- lapply(u, function(x) {
    tryCatch(list(iv = interval_or_fail(x, fname, .at), cond = NULL), error = function(e) {
      list(iv = NULL, cond = e)
    })
  })
  list(ivs = ivs, g = match(ivt, u))
}

# The condition abort_unsupported(msg) signals, to be signalled later.
# The condition of abort_unsupported(msg), built without signalling it (no
# backtrace: cheap enough to build for every call).
unsupported_cond <- function(msg) {
  rlang::error_cnd(
    class = c("sasonr_unsupported", "sasonr_error"),
    message = paste("Unsupported:", msg),
    sas_line = NULL
  )
}

# Write the NOTEs of the invalid rows and stop at the first row that fails
# loud, in row order (the order of the row-wise code): `note`: per row NA (no
# NOTE) or the argument number of a numbered NOTE (0 for "Invalid argument");
# `cond`: per row NULL, the condition, or a function that writes the NOTEs of
# the row and stops; `args(i)`: the arguments of the rows i (one vector per
# argument).
# A value that is not finite (from R code) is shown as a missing value.
interval_events <- function(fname, note, cond, args, .at) {
  stops <- which(lengths(cond) > 0L)
  first_stop <- if (length(stops)) stops[1L] else length(note) + 1L
  rows <- which(!is.na(note) & seq_along(note) < first_stop)
  if (length(rows)) {
    a <- lapply(args(rows), function(v) {
      if (is.double(v)) {
        bad <- which(!is.na(v) & !is.finite(v))
        v[bad] <- NA_real_
      }
      v
    })
    note_invalid_rows(fname, note[rows], .at, a)
  }
  if (length(stops)) {
    cnd <- cond[[first_stop]]
    if (is.function(cnd)) cnd() else stop(cnd)
  }
  invisible()
}

#' @export
sas_fn_intck <- function(interval, from, to, method = "d", .at = NULL) {
  if (missing(method)) {
    out <- intck_fast(interval, from, to)
    if (!is.null(out)) {
      return(out)
    }
    return(intck_general(interval, from, to, .at = .at))
  }
  intck_general(interval, from, to, method, .at)
}

# INTCK for any interval, method and row (the fast path is intck_fast()).
intck_general <- function(interval, from, to, method = "d", .at = NULL) {
  has_m <- !missing(method)
  r <- recycle_n(interval, from, to, method)
  ivt <- r[[1]]
  a <- r[[2]]
  b <- r[[3]]
  m <- r[[4]]
  n <- length(ivt)
  out <- rep(NA_real_, n)
  if (n == 0L) {
    return(out)
  }
  note <- rep(NA_integer_, n)
  cond <- vector("list", n)
  gr <- interval_groups(ivt, "intck", .at)
  # the text of each distinct method, read once
  mu <- unique(m)
  mm <- tolower(strip_both(mu))[match(m, mu)]
  ok_raw <- nzchar(mm) & (startsWith("continuous", mm) | startsWith("discrete", mm))
  ok_m <- ok_raw %in% TRUE
  cont <- !is.na(mm) & nzchar(mm) & substr(mm, 1L, 1L) == "c"
  for (j in seq_along(gr$ivs)) {
    rows <- which(gr$g == j)
    gi <- gr$ivs[[j]]
    if (!is.null(gi$cond)) {
      cond[rows] <- list(gi$cond)
      next
    }
    iv <- gi$iv
    if (is.null(iv)) {
      note[rows] <- 0L
      next
    }
    ra <- is.na(a[rows]) | (date_in_range_vec(a[rows], iv) %in% TRUE)
    rb <- is.na(b[rows]) | (date_in_range_vec(b[rows], iv) %in% TRUE)
    # a missing method (from R code) with dates in range: the row-wise code
    # stopped on the missing condition
    na_m <- is.na(ok_raw[rows]) & ra & rb
    cond[rows[na_m]] <- list(simpleError("missing value where TRUE/FALSE needed"))
    bad <- !ok_m[rows] | !ra | !rb
    bad[na_m] <- FALSE
    note[rows[bad]] <- 0L
    rows <- rows[!bad & !na_m]
    if (iv$base %in% interval_narrow && has_m && length(rows)) {
      cond[rows] <- list(unsupported_cond(paste0(
        "INTCK with the ",
        toupper(iv$base),
        " interval and an explicit method (only the default is supported)"
      )))
      next
    }
    rows <- rows[!is.na(a[rows]) & !is.na(b[rows])]
    if (!length(rows)) {
      next
    }
    if (iv$base == "weekday") {
      out[rows] <- weekday_intck(a[rows], b[rows])
      next
    }
    cr <- rows[cont[rows]]
    dr <- rows[!cont[rows]]
    if (length(dr)) {
      out[dr] <- block_index(interval_index(b[dr], iv), iv) -
        block_index(interval_index(a[dr], iv), iv)
    }
    if (length(cr)) {
      res <- intck_continuous(iv, a[cr], b[cr])
      out[cr] <- res$n
      # a step outside the date range: INTNX's NOTE, then the row-wise code
      # stopped on the missing value
      for (q in which(!is.na(res$fail))) {
        i <- cr[q]
        cond[[i]] <- local({
          args <- list(ivt[i], a[i], res$fail[q], "s")
          function() {
            note_invalid_arg("intnx", NULL, NULL, args)
            stop("missing value where TRUE/FALSE needed", call. = FALSE)
          }
        })
      }
    }
  }
  interval_events(
    "intck",
    note,
    cond,
    function(i) c(list(ivt[i], a[i], b[i]), if (has_m) list(m[i])),
    .at
  )
  out
}

# The continuous method: whole intervals from a's position, rounded toward
# minus infinity, i.e. the largest n with INTNX(interval, a, n, 'S') <= b.
# DAY, WEEK, HOUR, MINUTE, SECOND: by division; other intervals: from the
# number of interval boundaries crossed, adjusted until INTNX brackets b.
intck_continuous <- function(iv, a, b) {
  if (iv$base %in% c("day", "hour", "minute", "second", "week")) {
    unit <- switch(
      iv$base,
      day = if (iv$dt) 86400 else 1,
      week = if (iv$dt) 7 * 86400 else 7,
      hour = 3600,
      minute = 60,
      second = 1
    )
    return(list(n = trunc((b - a) / (unit * iv$mult)), fail = rep(NA_real_, length(a))))
  }
  same <- function(k) intnx_core(iv, a, k, rep("s", length(a)))$value
  n <- block_index(interval_index(b, iv), iv) - block_index(interval_index(a, iv), iv)
  repeat {
    hi <- which(same(n) > b)
    if (!length(hi)) {
      break
    }
    n[hi] <- n[hi] - 1
  }
  repeat {
    lo <- which(same(n + 1) <= b)
    if (!length(lo)) {
      break
    }
    n[lo] <- n[lo] + 1
  }
  # the row-wise code stepped through INTNX(interval, a, j, 'S') for j = 1 ..
  # n + 1 (b >= a) or -1 .. n (b < a); a step whose target block starts
  # outside the SAS date range wrote INTNX's NOTE and stopped there
  blk_a <- block_index(interval_index(a, iv), iv)
  first_of <- function(j) interval_start(block_first(blk_a + j, iv), iv)
  fail <- rep(NA_real_, length(a))
  up <- which(b >= a & !(date_in_range_vec(first_of(n + 1), iv) %in% TRUE))
  fail[up] <- n[up] + 1
  dn <- which(b < a & !(date_in_range_vec(first_of(n), iv) %in% TRUE))
  if (length(dn)) {
    # the largest j <= -1 whose block starts before the range
    lo_v <- if (iv$dt) -138061 * 86400 else -138061
    blk_lo <- block_index(interval_index(lo_v, iv), iv)
    before <- blk_lo - (interval_start(block_first(blk_lo, iv), iv) >= lo_v)
    fail[dn] <- pmin(-1, before - blk_a[dn])
  }
  list(n = n, fail = fail)
}

#' @export
sas_fn_intnx <- function(interval, start, n, align = "b", .at = NULL) {
  out <- intnx_fast(interval, start, n, align)
  if (!is.null(out)) {
    return(out)
  }
  if (missing(align)) {
    return(intnx_general(interval, start, n, .at = .at))
  }
  intnx_general(interval, start, n, align, .at)
}

# INTNX for any interval, alignment and row (the fast path is intnx_fast()).
intnx_general <- function(interval, start, n, align = "b", .at = NULL) {
  has_al <- !missing(align)
  r <- recycle_n(interval, start, n, align)
  ivt <- r[[1]]
  s <- r[[2]]
  k <- r[[3]]
  al_in <- r[[4]]
  len <- length(ivt)
  out <- rep(NA_real_, len)
  if (len == 0L) {
    return(out)
  }
  note <- rep(NA_integer_, len)
  cond <- vector("list", len)
  gr <- interval_groups(ivt, "intnx", .at)
  # the text of each distinct alignment, read once
  au <- unique(al_in)
  al_txt <- tolower(strip_both(au))[match(al_in, au)]
  al <- unname(c(
    b = "b",
    beginning = "b",
    m = "m",
    middle = "m",
    e = "e",
    end = "e",
    s = "s",
    same = "s",
    sameday = "s"
  )[al_txt])
  for (j in seq_along(gr$ivs)) {
    rows <- which(gr$g == j)
    gi <- gr$ivs[[j]]
    if (!is.null(gi$cond)) {
      cond[rows] <- list(gi$cond)
      next
    }
    iv <- gi$iv
    if (is.null(iv)) {
      note[rows] <- 1L
      next
    }
    # an explicit 'B' is the default
    if (iv$base %in% interval_narrow && has_al) {
      ab <- rows[!al_txt[rows] %in% c("b", "beginning")]
      if (length(ab)) {
        cond[ab] <- list(unsupported_cond(paste0(
          "INTNX with the ",
          toupper(iv$base),
          " interval and an alignment other than the default (not supported)"
        )))
      }
      rows <- setdiff(rows, ab)
    }
    bad_al <- rows[is.na(al[rows])]
    note[bad_al] <- 4L
    rows <- setdiff(rows, bad_al)
    rows <- rows[!is.na(s[rows]) & !is.na(k[rows])]
    # a non-integer increment is rounded toward minus infinity
    kf <- floor(k[rows])
    inr <- date_in_range_vec(s[rows], iv)
    note[rows[!inr]] <- 0L
    kf <- kf[inr]
    rows <- rows[inr]
    if (!length(rows)) {
      next
    }
    if (iv$base == "weekday") {
      z <- weekday_zero_weekend(s[rows], kf)
      if (any(z)) {
        cond[rows[z]] <- list(unsupported_cond(
          "INTNX with the WEEKDAY interval and an increment of 0 on a weekend (not supported)"
        ))
      }
      out[rows[!z]] <- weekday_shift(s[rows[!z]], kf[!z])
      next
    }
    # increments beyond 1E7, or a target block outside the SAS date range
    far <- abs(kf) > 1e7
    note[rows[far]] <- 0L
    rows <- rows[!far]
    kf <- kf[!far]
    if (!length(rows)) {
      next
    }
    v <- intnx_core(iv, s[rows], kf, al[rows])
    inr <- date_in_range_vec(v$first, iv) %in% TRUE
    note[rows[!inr]] <- 0L
    out[rows[inr]] <- v$value[inr]
  }
  interval_events(
    "intnx",
    note,
    cond,
    function(i) c(list(ivt[i], s[i], k[i]), if (has_al) list(al_in[i])),
    .at
  )
  out
}

# Fast paths of INTNX and INTCK ------------------------------------------------

# The DAY interval (no multiplier or shift) and the MONTH, QTR and YEAR
# intervals (multipliers; MONTH shifts up to the multiplier) of date values
# from 1 January 1582 to 31 December 3999: the block arithmetic of the general
# code (block_index(), block_first()) with the IDate calendar of data.table
# and a table of the first days of the months (fast_month_tab()).
# They return NULL whenever a row needs more (a value or target outside those
# years, a NOTE, another interval or alignment, recycling); the caller then
# runs the general code on all rows.

# First day of 1582 and of 4000 (SAS days).
fast_day_lo <- -138061
fast_day_hi <- 745095

# The interval text when a fast path covers it (parse_interval() fields, `u`:
# months per base interval, 0 for DAY), else NULL.
fast_interval <- function(interval) {
  if (!is.character(interval) || length(interval) != 1L || is.na(interval)) {
    return(NULL)
  }
  iv <- parse_interval(interval)
  if (is.null(iv) || iv$dt) {
    return(NULL)
  }
  if (iv$base == "day") {
    if (iv$mult != 1 || iv$shift != 1) {
      return(NULL)
    }
    iv$u <- 0
    return(iv)
  }
  if (!iv$base %in% c("month", "qtr", "year")) {
    return(NULL)
  }
  if (
    iv$shift != 1 &&
      (iv$base != "month" || iv$shift != floor(iv$shift) || iv$shift < 1 || iv$shift > iv$mult)
  ) {
    return(NULL)
  }
  iv$u <- switch(iv$base, month = 1, qtr = 3, year = 12)
  iv
}

# Calendar fields of SAS days in 1582-3999 (integers).
fast_ymd <- function(day) {
  p <- structure(as.integer(floor(day) - 3653), class = c("IDate", "Date"))
  list(y = data.table::year(p), m = data.table::month(p), d = data.table::mday(p))
}

# The first day (SAS day) of each month from January 1582 to January 4000;
# element mi + 4537 for month index mi (months since January 1960).  Made
# once, at the first use.
fast_month_tab <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      tab <<- as.numeric(seq(as.Date("1582-01-01"), as.Date("4000-01-01"), by = "month")) + 3653
    }
    tab
  }
})

# The interval index (interval_index()) of values in range: NULL when a value
# is outside 1582-3999 (DAY: outside the SAS date range).
fast_index <- function(v, iv) {
  if (iv$u == 0) {
    if (!all(v >= -138061 & v <= 6589335)) {
      return(NULL)
    }
    return(floor(v))
  }
  if (!all(v >= fast_day_lo & v < fast_day_hi)) {
    return(NULL)
  }
  p <- fast_ymd(v)
  mi <- (p$y - 1960) * 12 + p$m - 1
  switch(iv$base, month = mi, qtr = (p$y - 1960) * 4 + (p$m - 1) %/% 3, year = p$y - 1960)
}

# Month index (months since January 1960) of base interval index k.
fast_month_index <- function(k, iv) k * iv$u

# First day of month index mi, or NULL when a month is outside 1582-3999.
fast_month_start <- function(mi) {
  y <- 1960 + mi %/% 12
  if (!all(y >= 1582 & y <= 3999)) {
    return(NULL)
  }
  fast_month_tab()[mi + 4537]
}

intnx_align_codes <- c(
  b = "b",
  beginning = "b",
  m = "m",
  middle = "m",
  e = "e",
  end = "e",
  s = "s",
  same = "s",
  sameday = "s"
)

intnx_fast <- function(interval, start, n, align) {
  len <- length(start)
  if (
    !is.double(start) ||
      !is.double(n) ||
      len == 0L ||
      (length(n) != len && length(n) != 1L) ||
      !is.character(align) ||
      length(align) != 1L ||
      is.na(align)
  ) {
    return(NULL)
  }
  al <- intnx_align_codes[tolower(strip_both(align))]
  if (is.na(al)) {
    return(NULL)
  }
  iv <- fast_interval(interval)
  if (is.null(iv)) {
    return(NULL)
  }
  k <- floor(n)
  if (length(k) != len) {
    k <- rep_len(k, len)
  }
  live <- !is.na(start) & !is.na(k)
  out <- rep(NA_real_, len)
  i <- if (all(live)) NULL else which(live)
  s <- if (is.null(i)) start else start[i]
  if (!length(s)) {
    return(out)
  }
  if (!is.null(i)) {
    k <- k[i]
  }
  idx <- fast_index(s, iv)
  if (is.null(idx)) {
    return(NULL)
  }
  blk <- block_index(idx, iv) + k
  if (iv$u == 0) {
    first <- block_first(blk, iv)
    if (!all(first >= -138061 & first <= 6589335)) {
      return(NULL)
    }
    last <- block_first(blk + 1, iv) - 1
    val <- switch(
      al,
      b = first,
      e = last,
      m = floor((first + last) / 2),
      s = first + (s - floor(s))
    )
  } else {
    first <- fast_month_start(fast_month_index(block_first(blk, iv), iv))
    nxt <- if (is.null(first)) {
      NULL
    } else {
      fast_month_start(fast_month_index(block_first(blk + 1, iv), iv))
    }
    if (is.null(nxt)) {
      return(NULL)
    }
    last <- nxt - 1
    val <- switch(
      al,
      b = first,
      e = last,
      m = floor((first + last) / 2),
      s = {
        # the same month and day in the target block (the last day of a
        # shorter month)
        p0 <- fast_ymd(s)
        mon_off <- (p0$y - 1960) *
          12 +
          p0$m -
          1 -
          fast_month_index(block_first(block_index(idx, iv), iv), iv)
        mt <- fast_month_index(block_first(blk, iv), iv) + mon_off
        tab <- fast_month_tab()
        st <- tab[mt + 4537]
        st + pmin(p0$d, tab[mt + 4538] - st) - 1
      }
    )
  }
  if (is.null(i)) {
    return(val)
  }
  out[i] <- val
  out
}

intck_fast <- function(interval, from, to) {
  len <- length(from)
  if (!is.double(from) || !is.double(to) || len == 0L || length(to) != len) {
    return(NULL)
  }
  iv <- fast_interval(interval)
  if (is.null(iv)) {
    return(NULL)
  }
  live <- !is.na(from) & !is.na(to)
  out <- rep(NA_real_, len)
  i <- if (all(live)) NULL else which(live)
  a <- if (is.null(i)) from else from[i]
  if (!length(a)) {
    return(out)
  }
  b <- if (is.null(i)) to else to[i]
  ia <- fast_index(a, iv)
  ib <- if (is.null(ia)) NULL else fast_index(b, iv)
  if (is.null(ib)) {
    return(NULL)
  }
  val <- block_index(ib, iv) - block_index(ia, iv)
  if (is.null(i)) {
    return(val)
  }
  out[i] <- val
  out
}

# Variable information (compile-time values are generated directly) ---------------

# Function catalogue additions -----------------------------------------------------

fn_table <- utils::modifyList(
  fn_table,
  list(
    substrn = fn_spec("char", 2, 3, "arg"),
    char = fn_spec("char", 2, 2, 1L),
    first = fn_spec("char", 1, 1, 1L),
    compbl = fn_spec("char", 1, 1, "arg"),
    compress = fn_spec("char", 1, 3, "arg"),
    exist = fn_spec("num", 1, 2),
    find = fn_spec("num", 2, 4),
    findc = fn_spec("num", 2, 4),
    findw = fn_spec("num", 2, 5),
    indexw = fn_spec("num", 2, 3),
    verify = fn_spec("num", 2, Inf),
    count = fn_spec("num", 2, 3),
    countc = fn_spec("num", 2, 3),
    countw = fn_spec("num", 1, 3),
    scan = fn_spec("char", 2, 4, "arg"),
    transtrn = fn_spec("char", 3, 3, 200L),
    translate = fn_spec("char", 3, Inf, "arg"),
    propcase = fn_spec("char", 1, 2, "arg"),
    lengthc = fn_spec("num", 1),
    lengthm = fn_spec("num", 1),
    "repeat" = fn_spec("char", 2, 2, 200L),
    quote = fn_spec("char", 1, 2, 200L),
    dequote = fn_spec("char", 1, 1, "arg"),
    anyalpha = fn_spec("num", 1, 2),
    anydigit = fn_spec("num", 1, 2),
    anyalnum = fn_spec("num", 1, 2),
    anyspace = fn_spec("num", 1, 2),
    anypunct = fn_spec("num", 1, 2),
    anyupper = fn_spec("num", 1, 2),
    anylower = fn_spec("num", 1, 2),
    notalpha = fn_spec("num", 1, 2),
    notdigit = fn_spec("num", 1, 2),
    notalnum = fn_spec("num", 1, 2),
    notspace = fn_spec("num", 1, 2),
    notupper = fn_spec("num", 1, 2),
    notlower = fn_spec("num", 1, 2),
    notpunct = fn_spec("num", 1, 2),
    anyprint = fn_spec("num", 1, 2),
    notprint = fn_spec("num", 1, 2),
    klength = fn_spec("num", 1),
    byte = fn_spec("char", 1, 1, 1L),
    rank = fn_spec("num", 1),
    ifc = fn_spec("char", 3, 4, 200L),
    ifn = fn_spec("num", 3, 4),
    choosec = fn_spec("char", 2, Inf, 200L),
    choosen = fn_spec("num", 2, Inf),
    whichc = fn_spec("num", 2, Inf),
    whichn = fn_spec("num", 2, Inf),
    compare = fn_spec("num", 2, 3),
    symget = fn_spec("char", 1, 1, 200L),
    prxparse = fn_spec("num", 1),
    prxmatch = fn_spec("num", 2),
    prxchange = fn_spec("char", 3, 3, 200L),
    rounde = fn_spec("num", 1, 2),
    roundz = fn_spec("num", 1, 2),
    intz = fn_spec("num", 1),
    floorz = fn_spec("num", 1),
    ceilz = fn_spec("num", 1),
    modz = fn_spec("num", 2),
    log2 = fn_spec("num", 1),
    median = fn_spec("num", 1, Inf),
    std = fn_spec("num", 1, Inf),
    var = fn_spec("num", 1, Inf),
    stderr = fn_spec("num", 1, Inf),
    cv = fn_spec("num", 1, Inf),
    range = fn_spec("num", 1, Inf),
    css = fn_spec("num", 1, Inf),
    uss = fn_spec("num", 1, Inf),
    geomean = fn_spec("num", 1, Inf),
    harmean = fn_spec("num", 1, Inf),
    skewness = fn_spec("num", 1, Inf),
    kurtosis = fn_spec("num", 1, Inf),
    largest = fn_spec("num", 2, Inf),
    smallest = fn_spec("num", 2, Inf),
    ordinal = fn_spec("num", 2, Inf),
    cmiss = fn_spec("num", 1, Inf),
    fact = fn_spec("num", 1),
    comb = fn_spec("num", 2),
    perm = fn_spec("num", 1, 2),
    gamma = fn_spec("num", 1),
    lgamma = fn_spec("num", 1),
    beta = fn_spec("num", 2),
    logbeta = fn_spec("num", 2),
    gcd = fn_spec("num", 1, Inf),
    lcm = fn_spec("num", 1, Inf),
    divide = fn_spec("num", 2),
    sin = fn_spec("num", 1),
    cos = fn_spec("num", 1),
    tan = fn_spec("num", 1),
    arsin = fn_spec("num", 1),
    arcos = fn_spec("num", 1),
    atan = fn_spec("num", 1),
    atan2 = fn_spec("num", 2),
    sinh = fn_spec("num", 1),
    cosh = fn_spec("num", 1),
    tanh = fn_spec("num", 1),
    constant = fn_spec("num", 1, 2),
    probnorm = fn_spec("num", 1),
    probit = fn_spec("num", 1),
    probt = fn_spec("num", 2, 3),
    probchi = fn_spec("num", 2, 3),
    probf = fn_spec("num", 3, 4),
    tinv = fn_spec("num", 2, 3),
    cinv = fn_spec("num", 2, 3),
    finv = fn_spec("num", 3, 4),
    probbnml = fn_spec("num", 3),
    poisson = fn_spec("num", 2),
    cdf = fn_spec("num", 2, 6),
    sdf = fn_spec("num", 2, 6),
    pdf = fn_spec("num", 2, 6),
    quantile = fn_spec("num", 2, 6),
    logpdf = fn_spec("num", 2, 6),
    logcdf = fn_spec("num", 2, 6),
    logsdf = fn_spec("num", 2, 6),
    dhms = fn_spec("num", 4),
    datetime = fn_spec("num", 0),
    time = fn_spec("num", 0),
    juldate = fn_spec("num", 1),
    juldate7 = fn_spec("num", 1),
    datejul = fn_spec("num", 1),
    week = fn_spec("num", 1, 2),
    datdif = fn_spec("num", 3),
    yrdif = fn_spec("num", 2, 3),
    intck = fn_spec("num", 3, 4),
    intnx = fn_spec("num", 3, 4),
    put = fn_spec("char", 1, 1, "fmt"),
    input = fn_spec("num", 1, 1),
    putn = fn_spec("char", 2, 4, 200L),
    putc = fn_spec("char", 2, 3, "arg"),
    inputn = fn_spec("num", 2, 4),
    inputc = fn_spec("char", 2, 3, 200L),
    vname = fn_spec("char", 1, 1, 200L),
    vlength = fn_spec("num", 1),
    vtype = fn_spec("char", 1, 1, 1L),
    vlabel = fn_spec("char", 1, 1, 200L),
    vformat = fn_spec("char", 1, 1, 200L),
    vformatn = fn_spec("char", 1, 1, 200L),
    vformatw = fn_spec("num", 1),
    vformatd = fn_spec("num", 1),
    vvalue = fn_spec("char", 1, 1, 200L),
    vinformat = fn_spec("char", 1, 1, 200L),
    lbound = fn_spec("num", 1, 2),
    hbound = fn_spec("num", 1, 2),
    missing = fn_spec("num", 1)
  )
)

# Argument types of functions that convert mismatched arguments (see
# convert_fn_args()).
fn_arg_types <- list(
  substr = c("char", "num", "num"),
  ksubstr = c("char", "num", "num"),
  scan = c("char", "num", "char", "char"),
  compress = c("char", "char", "char"),
  index = c("char", "char"),
  round = c("num", "num"),
  intnx = c("char", "num", "num", "char"),
  intck = c("char", "num", "num", "char"),
  catx = "char"
)
# Functions whose maximum number of arguments is the SAS maximum (more is a
# compile-time error, ERROR 72-185, rather than an unimplemented option).
fn_max_exact <- c("substr", "scan", "compress", "index", "round", "intnx", "intck")

fn_table <- utils::modifyList(
  fn_table,
  list(cvt_n2c = fn_spec("char", 1, 2, 12L), cvt_c2n = fn_spec("num", 1, 2))
)

#' @export
sas_rt_cvt_n2c <- function(x, len = NULL) {
  s <- sas_fmt_best(x, 12L)
  if (is.null(len) || len >= 12L) {
    return(s)
  }
  # assigned to a shorter variable: the rightmost characters
  cut <- substr(s, 1L, 12L - len)
  if (any(grepl("[^ ]", cut))) {
    abort_unsupported(paste0(
      "a number whose BEST12. text is longer than the ",
      len,
      " characters of the variable it is assigned to"
    ))
  }
  substr(s, 12L - len + 1L, 12L)
}

#' @export
sas_rt_cvt_c2n <- function(x, name = NULL, .at = NULL) {
  s <- strip_both(x)
  ok <- grepl("^[-+]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][-+]?[0-9]+)?$", s)
  out <- rep(NA_real_, length(s))
  out[ok] <- as.numeric(s[ok])
  bad <- !ok & nzchar(s) & s != "."
  if (any(bad)) {
    .at <- .fn_sink$place_check(.at)
    .fn_sink$error(sprintf(
      "NOTE: Invalid numeric data, %s'%s' , at line %d column %d.",
      if (is.null(name)) "" else paste0(name, "="),
      s[which(bad)[1]],
      vctrs::vec_cast(.at[1] %||% NA, integer()),
      vctrs::vec_cast(.at[2] %||% NA, integer())
    ))
  }
  out
}

# Functions whose arguments can be invalid (data error, _ERROR_ = 1).
# fmt: skip
err_fns <- c(
  "substr", "ksubstr", "sqrt", "exp", "log", "log10", "log2", "mod", "modz", "mdy", "input",
  "inputn", "fact", "gamma", "arsin", "arcos", "intck", "intnx", "symget", "scan", "round",
  "rounde", "roundz", "catx", "cat", "cats", "catt", "cvt_c2n", "prxparse", "prxmatch", "prxchange",
  "band", "bor", "bxor", "bnot", "blshift", "brshift", "mean"
)

# Functions that take a variable reference rather than a value.
var_info_fns <- c(
  "vname",
  "vlength",
  "vtype",
  "vlabel",
  "vformat",
  "vformatn",
  "vformatw",
  "vformatd",
  "vinformat",
  "vvalue"
)

# CALL SORTN / SORTC / MISSING on whole columns: a tibble whose columns are
# the arguments (named as the arguments; unnamed: ..1, ..2, ...), used as
# `df |> dplyr::mutate(sas_call_sortn(a = a, b = b))`.
# SORTN sorts each row in the numeric SAS order (._ < . < .A < ... < .Z <
# numbers); SORTC in the character order (trailing blanks ignored, byte
# order); MISSING sets every cell to missing (blank for character columns).
# The work is one long vector over all cells: order(row, missing code, value).
call_col_names <- function(xs) {
  nms <- names(xs) %||% rep("", length(xs))
  nms[!nzchar(nms)] <- paste0("..", which(!nzchar(nms)))
  nms
}

call_col_check <- function(xs, nms, what) {
  if (!length(xs)) {
    rlang::abort(paste0("sas_call_", what, "() needs at least one column"), class = "sasonr_error")
  }
  n <- length(xs[[1]])
  if (any(vapply(xs, length, 1L) != n)) {
    rlang::abort(
      paste0("sas_call_", what, "() columns must have the same length"),
      class = "sasonr_error"
    )
  }
  n
}

# The sorted cell values of a row-major cell vector `v` (n rows x k columns):
# `row` is the row number of each cell, `kind` "n" (numeric SAS order: ._ < .
# < .A < ... < .Z < numbers) or "c" (character order: trailing blanks ignored,
# byte order; wide characters fail loud).  The core of sas_call_sortn(),
# sas_call_sortc() and of the row-by-row (L3) generator (one call per row, no
# tibble).
call_sort_cells <- function(v, row, kind) {
  if (kind == "c") {
    if (any(chr_wide(v))) {
      chr_wide_gate("sortc")
    }
    ord <- order(row, chr_order_key(v), method = "radix")
  } else {
    codes <- sas_miss_code(v)
    key <- codes
    key[is.na(key)] <- 99L
    val <- v
    val[is.na(val)] <- 0
    ord <- order(row, key, val, method = "radix")
  }
  v[ord]
}

# The sorted cells of a masked call: only the rows where `.rows` is TRUE are
# computed (the rows outside the mask are never looked at: a wide character
# there does not fail loud); the other rows keep their values.
call_sort_masked <- function(v, row, kind, .rows, k) {
  if (is.null(.rows)) {
    return(call_sort_cells(v, row, kind))
  }
  sel <- rep(.rows %in% TRUE, each = k)
  out <- v
  if (any(sel)) {
    out[sel] <- call_sort_cells(v[sel], row[sel], kind)
  }
  out
}

call_rows_check <- function(.rows, n) {
  if (!is.null(.rows) && (!is.logical(.rows) || length(.rows) != n)) {
    rlang::abort(
      ".rows must be NULL or a logical vector of the columns' length",
      class = "sasonr_error"
    )
  }
  invisible()
}

#' CALL SORTN / SORTC / MISSING on whole columns
#'
#' `sas_call_sortn()` sorts the columns `...` per row in the numeric SAS order
#' (`._ < . < .A < ... < .Z < numbers`; missing values first).
#' `sas_call_sortc()` sorts them per row in the character order (trailing
#' blanks ignored, byte order); all-numeric columns are sorted in the numeric
#' order; a mix of numeric and character columns is an error.
#' `sas_call_missing()` sets them to missing (`NA_real_` or `""`).
#' The columns of the result are named as the arguments (unnamed arguments are
#' `..1`, `..2`, ...), for use inside `dplyr::mutate()`.
#' @param ... the columns; all of the same length
#' @param .at the SAS place of the call (unused)
#' @param .rows optional logical mask: only the rows where it is `TRUE` are
#'   sorted (or set to missing); the other rows keep their values
#' @return A tibble with one column per argument
#' @export
sas_call_sortn <- function(..., .at = NULL, .rows = NULL) {
  xs <- list(...)
  nms <- call_col_names(xs)
  n <- call_col_check(xs, nms, "sortn")
  call_rows_check(.rows, n)
  if (!all(vapply(xs, is.numeric, TRUE))) {
    rlang::abort("sas_call_sortn() takes numeric columns", class = "sasonr_error")
  }
  k <- length(xs)
  if (n == 0L) {
    return(tibble::as_tibble(
      stats::setNames(rep(list(numeric()), k), nms),
      .name_repair = "minimal"
    ))
  }
  v <- as.vector(t(do.call(cbind, xs)))
  row <- rep(seq_len(n), each = k)
  sorted <- call_sort_masked(v, row, "n", .rows, k)
  out <- tibble::as_tibble(
    matrix(sorted, nrow = n, ncol = k, byrow = TRUE),
    .name_repair = "minimal"
  )
  names(out) <- nms
  out
}

#' @rdname sas_call_sortn
#' @export
sas_call_sortc <- function(..., .at = NULL, .rows = NULL) {
  xs <- list(...)
  nms <- call_col_names(xs)
  n <- call_col_check(xs, nms, "sortc")
  call_rows_check(.rows, n)
  # all-numeric arguments sort too (the numeric order); a mix of numeric and
  # character arguments is an ERROR (sasonr refuses it: fail loud)
  is_chr <- all(vapply(xs, is.character, TRUE))
  is_num <- all(vapply(xs, is.numeric, TRUE))
  if (!is_chr && !is_num) {
    rlang::abort(
      "sas_call_sortc() takes character columns, or numeric columns",
      class = "sasonr_error"
    )
  }
  k <- length(xs)
  if (n == 0L) {
    return(tibble::as_tibble(
      stats::setNames(rep(list(if (is_num) numeric() else character()), k), nms),
      .name_repair = "minimal"
    ))
  }
  v <- as.vector(t(do.call(cbind, xs)))
  row <- rep(seq_len(n), each = k)
  sorted <- call_sort_masked(v, row, if (is_num) "n" else "c", .rows, k)
  out <- tibble::as_tibble(
    matrix(sorted, nrow = n, ncol = k, byrow = TRUE),
    .name_repair = "minimal"
  )
  names(out) <- nms
  out
}

#' @rdname sas_call_sortn
#' @export
sas_call_missing <- function(..., .at = NULL, .rows = NULL) {
  xs <- list(...)
  nms <- call_col_names(xs)
  n <- call_col_check(xs, nms, "missing")
  call_rows_check(.rows, n)
  keep <- if (is.null(.rows)) NULL else !(.rows %in% TRUE)
  out <- lapply(xs, function(x) {
    m <- if (is.character(x)) rep("", n) else rep(NA_real_, n)
    if (!is.null(keep)) {
      m[keep] <- x[keep]
    }
    m
  })
  names(out) <- nms
  tibble::as_tibble(out, .name_repair = "minimal")
}

# More functions ------------------------------------------------------------------------

# Bitwise functions on unsigned 32-bit integers (outside 0..2^32-1: missing).
bit32_op <- function(a, b, f, name, .at = NULL) {
  ab <- recycle_n(as.numeric(a), as.numeric(b))
  ab <- lapply(ab, trunc)
  ok <- !is.na(ab[[1]]) &
    !is.na(ab[[2]]) &
    ab[[1]] >= 0 &
    ab[[2]] >= 0 &
    ab[[1]] < 2^32 &
    ab[[2]] < 2^32
  out <- rep(NA_real_, length(ok))
  hi <- function(x) as.integer(floor(x / 65536))
  lo <- function(x) as.integer(x %% 65536)
  x <- ab[[1]][ok]
  y <- ab[[2]][ok]
  out[ok] <- f(hi(x), hi(y)) * 65536 + f(lo(x), lo(y))
  out
}
#' @export
sas_fn_band <- function(a, b, .at = NULL) bit32_op(a, b, bitwAnd, "band", .at)
#' @export
sas_fn_bor <- function(a, b, .at = NULL) bit32_op(a, b, bitwOr, "bor", .at)
#' @export
sas_fn_bxor <- function(a, b, .at = NULL) bit32_op(a, b, bitwXor, "bxor", .at)
#' @export
sas_fn_bnot <- function(a, .at = NULL) bit32_op(a, 2^32 - 1, bitwXor, "bnot", .at)
bit_shift <- function(a, n, f, name, .at) {
  a <- trunc(a)
  n <- trunc(n)
  bad <- !is.na(a) & !is.na(n) & (a < 0 | a >= 2^32 | n < 0 | n > 31)
  out <- f(a, n)
  out[bad | is.na(a) | is.na(n)] <- NA_real_
  out
}
#' @export
sas_fn_blshift <- function(a, n, .at = NULL) {
  bit_shift(a, n, function(a, n) (a * 2^n) %% 2^32, "blshift", .at)
}
#' @export
sas_fn_brshift <- function(a, n, .at = NULL) {
  bit_shift(a, n, function(a, n) floor(a / 2^n) + 0, "brshift", .at)
}

#' @export
sas_fn_collate <- function(start, end = NULL, len = NULL, .at = NULL) {
  has_end <- !is.null(end)
  a <- recycle_n(
    start,
    if (has_end) end else NA_real_,
    if (is.null(len)) NA_real_ else len
  )
  s <- a[[1]]
  out <- character(length(s))
  # missing or invalid arguments: blank (and _ERROR_, see fn_policy)
  ok <- !is.na(s) & s >= 0
  if (has_end) {
    e <- a[[2]]
    ok <- ok & !is.na(e) & e >= s
    last <- e
  } else {
    l <- a[[3]]
    hl <- !is.na(l)
    ok <- ok & (!hl | l > 0)
    last <- ifelse(hl, s + l - 1, 255)
  }
  i <- which(ok)
  if (!length(i)) {
    return(out)
  }
  from <- trunc(s[i])
  to <- pmin(255, trunc(last[i]))
  # the codes from `from` to `to` (descending when `to` is below `from`: a
  # length below 1, or a start beyond 255); codes above 255 are written as
  # nothing, with R's warning for each; an infinite start stops the call
  bad <- which(!is.finite(from))
  upto <- if (length(bad)) bad[1L] - 1L else length(i)
  big <- pmax(0, from - pmax(to, 256) + 1)
  for (j in which(seq_along(i) <= upto & is.finite(from) & big > 0)) {
    for (k in seq_len(big[j])) {
      warning("out-of-range values treated as 0 in coercion to raw", call. = FALSE)
    }
  }
  if (length(bad)) {
    stop("'from' must be a finite number", call. = FALSE)
  }
  lo <- pmax(1, pmin(from, to))
  hi <- pmin(255, pmax(from, to))
  txt <- substring(collate_chars(), lo, hi)
  down <- to < from
  txt[down] <- stringi::stri_reverse(txt[down])
  out[i] <- txt
  out
}

# The characters of the codes 1 to 255 (Latin-1) in one string, built once.
collate_chars <- local({
  tab <- NULL
  function() {
    if (is.null(tab)) {
      tab <<- paste(
        vapply(1:255, function(k) iconv(rawToChar(as.raw(k)), "latin1", "UTF-8"), ""),
        collapse = ""
      )
    }
    tab
  }
})

#' @export
sas_fn_nvalid <- function(x, opt = "v7", .at = NULL) {
  a <- recycle_n(as_sas_chr(x), opt)
  s <- chr_rtrim(a[[1]])
  o <- tolower(strip_both(a[[2]]))
  out <- rep(NA_real_, length(s))
  if (!length(s)) {
    return(out)
  }
  # a missing option is not a valid option: its rows stay missing (fn_policy)
  o[!nzchar(o)] <- "v7"
  v7 <- grepl("^[A-Za-z_][A-Za-z0-9_]{0,31}$", s)
  i <- which(o == "any")
  out[i] <- as.numeric(nchar(s[i]) >= 1 & nchar(s[i]) <= 32)
  i <- which(o == "v7")
  out[i] <- as.numeric(v7[i])
  i <- which(o == "nliteral")
  out[i] <- as.numeric(grepl("^(['\"]).*\\1[nN]$", s[i]) | v7[i])
  # UPCASE: a V7 name in upper case; other option values are invalid (fn_policy)
  i <- which(o == "upcase")
  out[i] <- as.numeric(grepl("^[A-Z_][A-Z0-9_]{0,31}$", s[i]))
  out
}
#' @export
sas_fn_pctl <- function(p, ..., .at = NULL) {
  m <- num_args(...)
  if (!nrow(m)) {
    return(numeric())
  }
  os_value(m, pctl_pos(rep_len(p, nrow(m)), rowSums(!is.na(m))))
}

fn_table <- utils::modifyList(
  fn_table,
  list(
    band = fn_spec("num", 2),
    bor = fn_spec("num", 2),
    bxor = fn_spec("num", 2),
    bnot = fn_spec("num", 1),
    blshift = fn_spec("num", 2),
    brshift = fn_spec("num", 2),
    collate = fn_spec("char", 1, 3, 200L),
    nvalid = fn_spec("num", 1, 2),
    pctl = fn_spec("num", 2, Inf)
  )
)

# The PROC SQL helper functions of sql_runtime.R (SQLCASE, SQLINLIST, SQLLIKE,
# SQLMONOTONIC), added last as before
fn_table <- utils::modifyList(
  fn_table,
  list(
    sqlcase = fn_spec("num", 3, Inf),
    sqlinlist = fn_spec("num", 2, Inf),
    sqllike = fn_spec("num", 2, 3),
    sqlmonotonic = fn_spec("num", 0)
  )
)
