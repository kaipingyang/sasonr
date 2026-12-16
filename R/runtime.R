# Runtime library: SAS value semantics used by generated R code.
#
# Every helper is vectorised so the same expression code works for L1/L2
# (columns inside dplyr verbs) and L3 (length-1 values in the PDV loop).
# Character values are stored blank-padded to their SAS length.

# Missing values ---------------------------------------------------------

#' SAS missing value
#'
#' `.` is `NA_real_`; special missing values `.A`-`.Z` and `._` are encoded as
#' NaN payloads so that they keep the SAS sort order `._ < . < .A < ... < .Z`.
#' @param code `"."`, `"._"`, or `".A"`-`".Z"` (the leading dot is optional).
#' @examples
#' sas_missing() # .  (NA_real_)
#' a <- sas_missing(".A")
#' is.na(a)
#' sas_f_missing(a) # SAS MISSING(.A) is 1
#' sas_f_max(a, 1) # missing values are ignored by MAX
#' @export
sas_missing <- function(code = ".") {
  code <- toupper(sub(".", "", code, fixed = TRUE))
  if (!nzchar(code)) {
    return(NA_real_)
  }
  idx <- if (code == "_") 0L else utf8ToInt(code) - 64L
  bytes <- as.raw(c(idx, 0x5A, 0x5A, 0, 0, 0, 0xF8, 0x7F))
  if (.Platform$endian == "big") {
    bytes <- rev(bytes)
  }
  readBin(bytes, "double", n = 1L)
}

# sas_missing() for a vector of codes (".A", "._", "." ...), all at once.
sas_missing_vec <- function(code) {
  code <- toupper(sub(".", "", code, fixed = TRUE))
  out <- rep(NA_real_, length(code))
  sp <- which(nzchar(code))
  if (length(sp)) {
    idx <- ifelse(code[sp] == "_", 0L, utf8ToInt(paste(code[sp], collapse = "")) - 64L)
    bytes <- rbind(
      as.raw(idx),
      as.raw(0x5A),
      as.raw(0x5A),
      as.raw(0),
      as.raw(0),
      as.raw(0),
      as.raw(0xF8),
      as.raw(0x7F)
    )
    if (.Platform$endian == "big") {
      bytes <- bytes[8:1, , drop = FALSE]
    }
    out[sp] <- readBin(as.vector(bytes), "double", n = length(sp))
  }
  out
}

# The special missing values (.A-.Z, ._) that haven gives as tagged NA,
# as sasonr's special missing values (sas_missing()); every other value and
# the attributes of `x` unchanged.  Used wherever haven reads a member.
haven_tagged_missing <- function(x) {
  if (!is.double(x) || !pkg_installed("haven")) {
    return(x)
  }
  tag <- haven::na_tag(x)
  at <- which(!is.na(tag))
  if (length(at)) {
    u <- unique(tag[at])
    vals <- vapply(u, function(t) sas_missing(paste0(".", t)), 1, USE.NAMES = FALSE)
    x[at] <- vals[match(tag[at], u)]
  }
  x
}

# Whether two values (data frames, lists, vectors) hold the same bytes:
# identical() treats 0 and -0 as equal and every NaN as the same value, so a
# member whose only change is .A to .B or 0 to -0 would look unchanged. Here
# doubles compare by their bits, special missing values by their codes.
bits_identical <- function(x, y) {
  identical(x, y, num.eq = FALSE) && nan_bits_identical(x, y)
}

# (x and y are identical() apart from NaN payloads)
nan_bits_identical <- function(x, y) {
  if (is.double(x)) {
    w <- which(is.nan(x))
    return(!length(w) || identical(writeBin(x[w], raw()), writeBin(y[w], raw())))
  }
  if (is.list(x)) {
    for (k in seq_along(x)) {
      if (!nan_bits_identical(x[[k]], y[[k]])) {
        return(FALSE)
      }
    }
  }
  TRUE
}

#' Rank of SAS missing values
#'
#' @return Integer vector: `NA` for non-missing, 0 for `._`, 1 for `.`,
#'   2-27 for `.A`-`.Z`.
#' @keywords internal
sas_miss_code <- function(x) {
  out <- rep(NA_integer_, length(x))
  if (!is.numeric(x)) {
    return(out)
  }
  na <- is.na(x)
  out[na] <- 1L
  nan <- which(is.nan(x))
  if (length(nan) > 0) {
    raw <- matrix(writeBin(x[nan], raw()), nrow = 8L)
    if (.Platform$endian == "big") {
      raw <- raw[8:1, , drop = FALSE]
    }
    special <- raw[2, ] == as.raw(0x5A) & raw[3, ] == as.raw(0x5A)
    idx <- as.integer(raw[1, ])
    out[nan[special]] <- ifelse(idx[special] == 0L, 0L, idx[special] + 1L)
  }
  out
}

sas_is_missing <- function(x) {
  if (is.character(x)) !nzchar(chr_rtrim(x)) else is.na(x)
}

miss_label <- function(code) {
  ifelse(code == 0L, "_", ifelse(code == 1L, ".", LETTERS[pmax(code - 1L, 1L)]))
}

# The text a format writes for missing values: OPTIONS MISSING= replaces the
# period of the ordinary missing value (not .A-.Z or ._) in the submission
# being run (a blank for MISSING='').
miss_text <- function(code) {
  lab <- miss_label(code)
  m <- .active$session$options$missing
  if (!is.null(m) && !identical(m, ".")) {
    lab[lab == "."] <- m
  }
  lab
}

# Character helpers -----------------------------------------------------

# The value without its trailing blanks (the blanks that pad a character
# variable to its length).
chr_rtrim <- function(x) {
  # a plain character vector of ASCII values: one pass in C++ that trims
  # each distinct value once (chr_trim.cpp); NULL for other bytes.  The
  # registered routine is called directly: the function layer does not use
  # the wrappers of cpp11.R (the lexer layer)
  if (is.character(x) && is.null(attributes(x))) {
    r <- .Call(`_sasonr_chr_rtrim_cpp`, x)
    if (!is.null(r)) {
      return(r)
    }
  }
  d <- chr_distinct(x)
  if (is.null(d)) {
    return(sub(" +$", "", x))
  }
  t <- sub(" +$", "", d$u)
  # no distinct value has trailing blanks: the vector as it is (no spreading)
  if (identical(t, d$u)) {
    return(x)
  }
  chr_distinct_map(d, t)
}

# The distinct values of a plain character vector (no attributes) whose
# values are all ASCII (NA allowed): `u`, the distinct values in order of
# first appearance, `g`, the position in `u` of each value, and `rep`,
# whether a value repeats (else `u` is the vector itself).  A per-value
# function runs once per distinct value (a padded column repeats few values);
# without a byte outside ASCII equal strings are the same string, so the
# result of each value is the result of its distinct value.  NULL for short
# vectors, vectors with attributes and vectors with a byte outside ASCII.
# (One hash pass gives both `u` and `g`: collapse::qG(); unique() and a
# match() for the spreading took two.)
chr_distinct <- function(x) {
  if (!is.character(x) || length(x) < 32L || !is.null(attributes(x))) {
    return(NULL)
  }
  g <- collapse::qG(x, sort = FALSE, na.exclude = FALSE, return.groups = TRUE)
  u <- attr(g, "groups")
  if (!all(stringi::stri_enc_isascii(u), na.rm = TRUE)) {
    return(NULL)
  }
  attributes(g) <- NULL
  list(u = u, g = g, rep = length(u) < length(x))
}

# The values of a per-distinct-value result `r` (one element per `d$u`)
# spread to all values.
chr_distinct_map <- function(d, r) if (d$rep) r[d$g] else r

# The data set with chr_rtrim() applied to its character columns (what
# dplyr::mutate(df, dplyr::across(dplyr::where(is.character), chr_rtrim))
# gives, without the cost of a mutate() for every data set of a result).
chr_rtrim_cols <- function(df) {
  for (j in which(vapply(df, is.character, NA, USE.NAMES = FALSE))) {
    df[[j]] <- chr_rtrim(df[[j]])
  }
  df
}

# Character values as keys of a byte-wise order (radix order): SAS compares
# character values as if the shorter one were padded with blanks, so a value
# that goes on with a byte below the blank sorts before its prefix ('a' || '02'x
# before 'a').  Without such bytes the values without trailing blanks are in
# the same order.  With them every byte of a value becomes two: a byte that is
# not blank is followed by 02x; a blank by 01x when the next byte that is not
# blank is below the blank, else 03x; the value ends with blank 02x (the
# blanks that pad it).  A key is twice as long as its value plus two bytes;
# three vectorised substitutions, linear in the total length.  NA stays NA.
# A padded column repeats few values: the keys are made once per distinct
# value (chr_distinct()) and spread to all values.
chr_order_key <- function(x) {
  d <- chr_distinct(x)
  if (!is.null(d)) {
    k <- chr_order_key_trimmed(sub(" +$", "", d$u))
    if (identical(k, d$u)) {
      return(x)
    }
    return(chr_distinct_map(d, k))
  }
  chr_order_key_trimmed(chr_rtrim(x))
}

# chr_order_key() of values without their trailing blanks.
chr_order_key_trimmed <- function(x) {
  if (!any(grepl("[\001-\037]", x, useBytes = TRUE))) {
    return(x)
  }
  ok <- which(!is.na(x))
  k <- gsub("([^ ])", "\\1\002", x[ok], useBytes = TRUE)
  # a blank: the next byte that is not blank (in the value: trailing blanks
  # are gone) below the blank, or not
  k <- gsub(" (?= *[\001-\037])", " \001", k, perl = TRUE, useBytes = TRUE)
  k <- gsub(" (?!\001)", " \003", k, perl = TRUE, useBytes = TRUE)
  k <- paste0(k, " \002")
  # keys compare byte by byte (a radix order needs a declared encoding)
  Encoding(k) <- "bytes"
  x[ok] <- k
  x
}

# Values with a byte outside ASCII.
chr_wide <- function(x) {
  # one value (row-wise code): its bytes, without compiling the pattern
  if (length(x) == 1L && is.character(x) && !is.na(x)) {
    return(any(charToRaw(x) > chr_ascii_max))
  }
  if (is.character(x)) {
    # a byte test without a pattern (NA: no byte outside ASCII)
    w <- !stringi::stri_enc_isascii(x)
    if (anyNA(w)) {
      w[is.na(w)] <- FALSE
    }
    return(w)
  }
  grepl("[^\\x01-\\x7f]", x, perl = TRUE, useBytes = TRUE)
}
chr_ascii_max <- as.raw(0x7f)

# One plain ASCII value: a character value of length 1, not missing, without
# attributes and without bytes outside ASCII (the single-value fast paths).
chr_ascii1 <- function(x) {
  is.character(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    is.null(attributes(x)) &&
    !any(charToRaw(x) > chr_ascii_max)
}

# The number of characters of one plain ASCII value without its trailing
# blanks (chr_rtrim(), counted).
chr_ascii1_rtrim_n <- function(x) {
  r <- charToRaw(x)
  k <- length(r)
  while (k > 0L && r[k] == chr_blank_raw) {
    k <- k - 1L
  }
  k
}
chr_blank_raw <- as.raw(0x20)
# Blanks to pad with: element k + 1 has k blanks.
chr_blanks <- strrep(" ", 0:256)

# The UTF-8 text of values with bytes outside ASCII: not supported in an R
# session that is not UTF-8, nor for bytes that are not valid UTF-8.
chr_utf8 <- function(x) {
  if (!isTRUE(l10n_info()[["UTF-8"]])) {
    abort_unsupported(
      "a character value with bytes outside ASCII in an R session that is not UTF-8"
    )
  }
  x <- enc2utf8(x)
  if (!all(validUTF8(x))) {
    abort_unsupported("a character value whose bytes are not valid UTF-8")
  }
  x
}

# Number of bytes of each value (the storage length of a character value).
chr_bytes <- function(x) {
  d <- chr_distinct(x)
  if (!is.null(d)) {
    return(chr_distinct_map(d, nchar(d$u)))
  }
  wide <- chr_wide(x) & !is.na(x)
  if (!any(wide)) {
    return(nchar(x))
  }
  n <- nchar(x, type = "bytes")
  n[is.na(x)] <- NA_integer_
  n[wide] <- nchar(chr_utf8(x[wide]), type = "bytes")
  n
}

# The byte counts of the values for max() and any(): those of the distinct
# values when chr_distinct() applies (not one per value), else chr_bytes().
chr_bytes_set <- function(x) {
  d <- chr_distinct(x)
  if (!is.null(d)) {
    return(nchar(d$u))
  }
  chr_bytes(x)
}

# Byte semantics of the character functions (UTF-8 session) -----------------
#
# Positions, lengths, counts and character lists count bytes.  A value with
# bytes outside ASCII is mapped to "byte text" (one character U+0000 to U+00FF
# per byte), so that the character-level code of a function works on bytes;
# a character result is mapped back and must be valid UTF-8 (a result that
# leaves part of a multi-byte character fails loud).  Case folding (the I
# modifier) and the class modifiers recognise ASCII letters only.

# Does a call need byte text?  Not inside a call that already uses it.
chr_any_wide <- function(...) {
  if (isTRUE(.fn_state$chr_bytes)) {
    return(FALSE)
  }
  for (a in list(...)) {
    if (is.character(a) && any(chr_wide(a), na.rm = TRUE)) return(TRUE)
  }
  FALSE
}

chr_to_bytes <- function(x) {
  if (!is.character(x)) {
    return(x)
  }
  w <- chr_wide(x) & !is.na(x)
  if (!any(w)) {
    return(x)
  }
  y <- chr_utf8(x[w])
  # one code point per byte (raw values: no code page mapping of 0x80-0x9F):
  # the bytes read as ISO-8859-1, whose code points are the byte values
  x[w] <- iconv(y, from = "ISO-8859-1", to = "UTF-8")
  x
}

chr_from_bytes <- function(x, name) {
  if (!is.character(x)) {
    return(x)
  }
  w <- chr_wide(x) & !is.na(x)
  if (!any(w)) {
    return(x)
  }
  # code points above 255 (or invalid text) have no byte: NA
  y <- iconv(x[w], from = "UTF-8", to = "ISO-8859-1")
  Encoding(y) <- "UTF-8"
  if (anyNA(y) || !all(validUTF8(y))) {
    abort_unsupported(sprintf("%s with a result that cuts a multi-byte character", toupper(name)))
  }
  x[w] <- y
  x
}

# Call `f` with its character arguments as byte text; `chr` maps a character
# result back.
chr_bytes_call <- function(name, f, args, chr = FALSE) {
  args <- lapply(args, chr_to_bytes)
  old <- .fn_state$chr_bytes
  .fn_state$chr_bytes <- TRUE
  on.exit(.fn_state$chr_bytes <- old, add = TRUE)
  out <- do.call(f, args)
  .fn_state$chr_bytes <- old
  if (chr) chr_from_bytes(out, name) else out
}

# Case folding of ASCII letters only (the I modifier).
ascii_lower <- function(x) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)
ascii_upper <- function(x) chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", x)

# sas_as_char() for values with bytes outside ASCII: the stored value is the
# first `len` bytes, padded with blanks to `len` bytes.  A cut inside a
# multi-byte character leaves bytes that are not a character: not supported.
sas_char_bytes <- function(x, len, wide) {
  len <- rep_len(len, length(x))
  out <- character(length(x))
  if (any(!wide)) {
    out[!wide] <- sas_as_char(x[!wide], len[!wide])
  }
  w <- which(wide)
  n <- len[w]
  if (anyNA(n) || any(n < 0)) {
    rlang::abort("sas_as_char(): a length that is missing or negative.", .internal = TRUE)
  }
  b <- chr_bytes_view(chr_utf8(x[w]))
  nb <- nchar(b)
  long <- nb > n
  if (any(long)) {
    t <- chr_bytes_back(substr(b[long], 1L, n[long]))
    cut <- !validUTF8(t)
    if (any(cut)) {
      abort_unsupported(sprintf(
        "a character value cut to %d bytes inside a multi-byte character",
        as.integer(n[long][which(cut)[1L]])
      ))
    }
    b[long] <- substr(b[long], 1L, n[long])
  }
  v <- chr_bytes_back(paste0(b, strrep(" ", pmax(0, n - nchar(b)))))
  out[w] <- v
  out
}

# Source text in UTF-8.  A string marked latin1 is read as ISO-8859-1 (the
# LATIN1 encoding, whose code points are the byte values): enc2utf8() would
# read it as CP1252 and turn the bytes 0x80-0x9F into other characters.
src_utf8 <- function(x) {
  l <- Encoding(x) == "latin1"
  if (any(l)) {
    x[l] <- iconv(x[l], "ISO-8859-1", "UTF-8")
  }
  enc2utf8(x)
}

# Values (valid UTF-8) as byte text: one character U+0000 to U+00FF per byte.
chr_bytes_view <- function(x) {
  # (ISO-8859-1, not R's "latin1", which may stand for CP1252)
  iconv(x, "ISO-8859-1", "UTF-8")
}

# Byte text back to the values whose bytes it holds (marked UTF-8).
chr_bytes_back <- function(x) {
  out <- iconv(x, "UTF-8", "ISO-8859-1")
  Encoding(out) <- "UTF-8"
  out
}

# A value as SAS character text: a number written with BEST12.  (A character
# NA passes through: the function layer has made it the blank value before,
# fn_layer_na_blank().)
as_sas_chr <- function(x) if (is.numeric(x)) sas_fmt_best(x, 12L) else x

# Character values of the value layer (comparisons, IN, BETWEEN, MIN/MAX,
# FIRST./LAST., ||, sas_as_char()): NA is the blank value " " (the missing
# value of a $1 variable), as a SAS character value is never missing; the one
# place of this rule for the value layer, as fn_layer_na_blank() is for the
# function layer.  Trailing blanks then count as for any blank value.
chr_blank_na <- function(x) {
  if (is.character(x) && anyNA(x)) {
    x[is.na(x)] <- " "
  }
  x
}

# Comparisons -------------------------------------------------------------

recycle2 <- function(a, b) {
  n <- if (length(a) == 0 || length(b) == 0) 0L else max(length(a), length(b))
  list(rep_len(a, n), rep_len(b, n))
}

chr_cmp <- function(a, b) {
  # two plain ASCII values (row-wise code): the bytes, the shorter value
  # padded with blanks
  if (length(a) == 1L && length(b) == 1L && chr_ascii1(a) && chr_ascii1(b)) {
    return(chr_cmp1(a, b))
  }
  # many values against one: once per distinct value
  if (length(b) == 1L && !is.null(d <- chr_distinct(a)) && d$rep) {
    return(chr_distinct_map(d, chr_cmp_vec(d$u, b)))
  }
  if (length(a) == 1L && !is.null(d <- chr_distinct(b)) && d$rep) {
    return(chr_distinct_map(d, chr_cmp_vec(a, d$u)))
  }
  chr_cmp_vec(a, b)
}

chr_cmp1 <- function(a, b) {
  # the same bytes (two plain ASCII values)
  if (a == b) {
    return(0L)
  }
  ra <- charToRaw(a)
  rb <- charToRaw(b)
  na <- length(ra)
  nb <- length(rb)
  if (na < nb) {
    ra <- c(ra, rep(chr_blank_raw, nb - na))
  } else if (nb < na) {
    rb <- c(rb, rep(chr_blank_raw, na - nb))
  }
  k <- which(ra != rb)
  if (!length(k)) {
    return(0L)
  }
  k <- k[1L]
  if (ra[k] < rb[k]) -1L else 1L
}

chr_cmp_vec <- function(a, b) {
  # NA is the blank value
  ab <- recycle2(chr_rtrim(chr_blank_na(a)), chr_rtrim(chr_blank_na(b)))
  a <- ab[[1]]
  b <- ab[[2]]
  n <- length(a)
  out <- integer(n)
  neq <- which(a != b)
  if (length(neq) > 0) {
    x <- chr_order_key(c(a[neq], b[neq]))
    r <- integer(length(x))
    r[order(x, method = "radix")] <- seq_along(x)
    k <- length(neq)
    out[neq] <- ifelse(r[seq_len(k)] < r[k + seq_len(k)], -1L, 1L)
  }
  out
}

#' Three-way SAS comparison (missing sorts lowest)
#'
#' `sub0 = TRUE` (the comparison operators): a number below the smallest
#' normal number compared with a number that is not compares as a zero; two
#' such numbers compared with each other fail loud (not known).  Otherwise any
#' such number fails loud.
#' @keywords internal
sas_cmp <- function(a, b, sub0 = FALSE) {
  # two numbers, neither missing (row-wise code)
  if (
    is.double(a) &&
      is.double(b) &&
      length(a) == 1L &&
      length(b) == 1L &&
      !is.object(a) &&
      !is.object(b) &&
      !is.na(a) &&
      !is.na(b) &&
      (a == 0 || abs(a) >= sas_double_min) &&
      (b == 0 || abs(b) >= sas_double_min)
  ) {
    return(as.integer(sign(a - b)))
  }
  if (has_subnormal(a) || has_subnormal(b)) {
    if (!isTRUE(sub0)) {
      abort_subnormal("a comparison")
    }
    ab <- recycle2(a, b)
    a <- ab[[1]]
    b <- ab[[2]]
    sa <- !is.na(a) & a != 0 & abs(a) < sas_double_min
    sb <- !is.na(b) & b != 0 & abs(b) < sas_double_min
    if (any(sa & sb)) {
      abort_subnormal("a comparison")
    }
    a[sa] <- 0
    b[sb] <- 0
  }
  if (is.character(a) || is.character(b)) {
    if (!(is.character(a) && is.character(b))) {
      abort_unsupported_construct("comparison between character and numeric values")
    }
    return(chr_cmp(a, b))
  }
  ab <- recycle2(as.numeric(a), as.numeric(b))
  a <- ab[[1]]
  b <- ab[[2]]
  out <- as.integer(sign(a - b))
  ma <- is.na(a)
  mb <- is.na(b)
  if (any(ma | mb)) {
    ca <- sas_miss_code(a)
    cb <- sas_miss_code(b)
    out[ma & !mb] <- -1L
    out[!ma & mb] <- 1L
    both <- ma & mb
    out[both] <- as.integer(sign(ca[both] - cb[both]))
  }
  out
}

#' Comparison chain `a < b < c`: every operand is evaluated once
#'
#' An op ending in `:` is a colon (truncated) comparison.
#' @export
#' @keywords internal
sas_rt_chain <- function(args, ops) {
  res <- TRUE
  for (k in seq_along(ops)) {
    op <- ops[k]
    colon <- endsWith(op, ":")
    v <- cmp_value(sub(":", "", op, fixed = TRUE), args[[k]], args[[k + 1L]], colon, "sas_rt_chain")
    res <- res & sas_true(v)
  }
  as.numeric(res)
}

# AND / OR with a short circuit --------------------------------------------------

# AND / OR in a DATA step whose right operand can have an effect (a NOTE,
# _ERROR_, a missing-value place): the right operand is evaluated only where
# the left one does not decide the result (AND: where it is true; OR: where it
# is false).  `b`: function(i) or function(i, pre) giving the right operand on
# the rows `i` (TRUE: all rows; in the row loop one value); `pre`: the values
# of the LAG / DIF calls of the right operand, evaluated on every row (their
# queues are updated also where the operand is skipped).

#' AND / OR that evaluate the right operand only where needed
#' @param a The left operand.
#' @param b A function of the rows to evaluate (and of `pre`) giving the right operand.
#' @param pre The values of the LAG / DIF calls of the right operand.
#' @return 1 or 0.
#' @export
#' @keywords internal
sas_rt_and_sc <- function(a, b, pre) {
  sc_logic(truth1(a, substitute(a)), b, if (missing(pre)) NULL else pre, decide = FALSE)
}
#' @rdname sas_rt_and_sc
#' @export
sas_rt_or_sc <- function(a, b, pre) {
  sc_logic(truth1(a, substitute(a)), b, if (missing(pre)) NULL else pre, decide = TRUE)
}

sc_logic <- function(ta, b, pre, decide) {
  # the left operand first, then the LAG / DIF calls, also where the right
  # operand is skipped
  force(ta)
  force(pre)
  call_b <- function(i) truth1(if (is.null(pre)) b(i) else b(i, pre), b)
  if (length(ta) == 1L) {
    if (ta == decide) {
      return(as.numeric(decide))
    }
    return(as.numeric(call_b(TRUE)))
  }
  out <- as.numeric(ta)
  i <- which(ta != decide)
  if (length(i)) {
    out[i] <- as.numeric(call_b(i))
  }
  out
}

# IF / ELSE assignments on the rows where they run ---------------------------

#' IF / ELSE IF chains that evaluate each branch only where it runs
#'
#' `sas_case_when(cond1 ~ value1, cond2 ~ value2, .default = value)` is an
#' IF / ELSE IF / ELSE chain (or a SELECT group) that assigns one variable,
#' as the SAS DATA step executes it:
#'
#' * The conditions are taken in order. Each condition is evaluated only on
#'   the rows that no earlier condition took, and its truth is the SAS truth
#'   of [sas_true()]: a missing value and 0 are false (a logical `NA` too).
#' * Each value is evaluated only on the rows where its condition is the
#'   first that holds; `.default` only on the rows where none holds. A value
#'   that would raise a NOTE or a data error on the other rows raises none
#'   there, as in a DATA step that runs row by row.
#' * Without `.default`, the rows where no condition holds get a missing
#'   value. To keep a variable's value there (an IF without ELSE), give the
#'   variable itself: `.default = x`.
#'
#' Unlike [dplyr::case_when()], which computes every value on every row and
#' then picks one, a value is computed only for the rows that take it. For
#' one condition, `sas_if(cond, then, else)` is the same.
#' Call it inside `dplyr::mutate()` (column names are the data's columns) or
#' with vectors of one length.
#'
#' @param ... Two-sided formulas `condition ~ value`. A condition gives one
#'   value per row (or one value for all rows); a value gives one value per
#'   row of its branch or one value for all of them.
#' @param .default The value of the rows where no condition holds.
#' @return A vector with one value per row, in the common type of the values.
#' @family SAS operators and values
#' @examples
#' df <- data.frame(x = c(4, 0, NA, 9))
#' # an ELSE IF chain; a missing x is false in both conditions
#' dplyr::mutate(
#'   df,
#'   g = sas_case_when(sas_gt(x, 5) ~ "hi", sas_gt(x, 1) ~ "md", .default = "lo")
#' )
#' # the division runs only on the rows where x is not 0 (no NOTE for 1 / 0)
#' dplyr::mutate(
#'   df,
#'   r = sas_case_when(sas_f_missing(x) ~ -1, sas_ne(x, 0) ~ sas_div(1, x), .default = 0)
#' )
#' @export
sas_case_when <- function(..., .default = NULL) {
  arms <- list(...)
  q_def <- rlang::enquo(.default)
  for (a in arms) {
    if (!rlang::is_formula(a, lhs = TRUE)) {
      rlang::abort(
        "Each argument of `sas_case_when()` must be a two-sided formula `condition ~ value`.",
        class = "sasonr_error"
      )
    }
  }
  env <- if (length(arms)) environment(arms[[1L]]) else parent.frame()
  cs <- case_scope(env)
  arms <- lapply(arms, function(a) {
    list(
      cond = list(e = rlang::f_lhs(a), env = environment(a)),
      val = list(e = rlang::f_rhs(a), env = environment(a))
    )
  })
  def <- if (rlang::quo_is_null(q_def)) {
    NULL
  } else {
    de <- rlang::quo_get_env(q_def)
    list(e = rlang::quo_get_expr(q_def), env = if (identical(de, emptyenv())) env else de)
  }
  case_run(arms, def, cs, "sas_case_when")
}

# sas_if() (data_step_form.R) is the chain of one condition: case_run() with
# the condition taken as it was evaluated (over every row of the call).
sas_if_run <- function(cond, e_cond, q_then, q_else, env) {
  cs <- case_scope(env)
  # (a constant branch has no environment of its own)
  qenv <- function(q) {
    e <- rlang::quo_get_env(q)
    if (identical(e, emptyenv())) env else e
  }
  arms <- list(list(
    cond = list(value = cond, e = e_cond),
    val = list(e = rlang::quo_get_expr(q_then), env = qenv(q_then))
  ))
  def <- list(e = rlang::quo_get_expr(q_else), env = qenv(q_else))
  case_run(arms, def, cs, "sas_if")
}

# The rows of a chain (sas_case_when(), sas_if()): `arms`, each a condition
# and a value (an expression `e` and its environment `env`, or for a
# condition its `value` over every row); `def` the default (NULL: none); `cs`
# (case_scope()) where the columns to subset live and, inside an outer
# branch, the number of rows.  Each condition is evaluated on the rows still
# undecided, each value on the rows of its branch; the work is linear (each
# row in at most one subset per arm, one scatter per arm).
case_run <- function(arms, def, cs, fn) {
  # the first condition over every row of the call gives the number of rows
  # (one value: the rows of the data mask, or of the outer branch)
  c1 <- NULL
  if (length(arms)) {
    ac <- arms[[1L]]$cond
    c1 <- if ("value" %in% names(ac)) ac$value else case_eval(ac$e, ac$env, cs, NULL)
  }
  n <- if (length(c1) != 1L) length(c1) else cs$n
  if (is.null(n)) {
    n <- if (isTRUE(cs$mask)) dplyr::n() else 1L
  }
  if (is.null(cs$envs) && !isTRUE(cs$mask)) {
    # vectors outside a data mask: those of that length in the calling
    # environment are the columns
    cs$local <- n
  }
  out <- NULL
  # a default that is a column (an IF without ELSE keeps the variable): the
  # rows no condition takes keep its values, the others are replaced (one
  # copy instead of a subset and a second scatter)
  if (!is.null(def) && is.symbol(def$e)) {
    col <- case_col(as.character(def$e), def$env, cs)
    if (!is.null(col) && length(col) == n) {
      out <- col
      def <- NULL
    }
  }
  rem <- seq_len(n)
  for (k in seq_along(arms)) {
    if (!length(rem)) {
      break
    }
    a <- arms[[k]]
    ac <- a$cond
    cond <- if (k == 1L) {
      c1
    } else if ("value" %in% names(ac)) {
      ac$value
    } else {
      case_eval(ac$e, ac$env, cs, if (length(rem) == n) NULL else rem)
    }
    if ((k == 1L || "value" %in% names(ac)) && length(cond) == n && length(rem) != n) {
      cond <- cond[rem]
    }
    hold <- truth(cond, ac$e)
    if (length(hold) == 1L) {
      hold <- rep_len(hold, length(rem))
    }
    if (length(hold) != length(rem)) {
      abort_unsupported_construct(paste0(fn, "() with a condition that is not one value per row"))
    }
    hit <- rem[hold]
    if (length(hit)) {
      v <- case_eval(a$val$e, a$val$env, cs, if (length(hit) == n) NULL else hit)
      out <- case_scatter(out, n, hit, v, fn)
    }
    rem <- rem[!hold]
  }
  if (!is.null(def) && (length(rem) || is.null(out))) {
    v <- case_eval(def$e, def$env, cs, if (length(rem) == n) NULL else rem)
    out <- case_scatter(out, n, rem, v, fn)
  }
  if (is.null(out)) {
    out <- rep(NA, n)
  }
  # a bare column, as dplyr::if_else() gives it
  if (!is.object(out) && !is.null(attributes(out))) {
    attributes(out) <- NULL
  }
  out
}

# Where the columns that case_run() subsets live: inside a dplyr data mask
# its column environments (from the mask's parent up to its top, `mask`
# TRUE); inside a branch of an outer chain the environment of that branch,
# which holds the columns it subset (`n` its rows); else none (vectors of
# the calling environment, case_run()).
case_scope <- function(env) {
  inner <- get0(".sasonr_case", envir = env, inherits = FALSE)
  if (!is.null(inner)) {
    return(inner)
  }
  if (exists(".__tidyeval_data_mask__.", envir = env, inherits = FALSE)) {
    # (the column environments of an rlang data mask lie between the mask
    # and its top environment; without a top only the mask's parent)
    top <- get0(".top_env", envir = env, inherits = FALSE)
    if (!is.environment(top)) {
      top <- parent.env(env)
    }
    envs <- list()
    p <- parent.env(env)
    while (!identical(p, globalenv()) && !identical(p, emptyenv())) {
      envs[[length(envs) + 1L]] <- p
      if (identical(p, top)) {
        break
      }
      p <- parent.env(p)
    }
    return(list(envs = envs, n = NULL, mask = TRUE))
  }
  list(envs = NULL, n = NULL, mask = FALSE)
}

# `e` evaluated in `env` on the rows `i` (NULL: all rows): the columns it
# names, subset to those rows, are bound in a child environment.
case_eval <- function(e, env, cs, i) {
  if (is.null(i) || !(is.call(e) || is.symbol(e))) {
    return(eval(e, env))
  }
  vars <- all.vars(e)
  sub <- NULL
  for (v in vars) {
    x <- case_col(v, env, cs)
    if (is.null(x)) {
      next
    }
    if (is.null(sub)) {
      sub <- new.env(parent = env)
    }
    assign(v, x[i], envir = sub)
  }
  if (is.null(sub)) {
    return(eval(e, env))
  }
  sub$.sasonr_case <- list(envs = list(sub), n = length(i), mask = FALSE)
  eval(e, sub)
}

# The column `v` of the scope `cs` seen from `env`, or NULL when `v` is not
# a column.
case_col <- function(v, env, cs) {
  if (!is.null(cs$local)) {
    x <- get0(v, envir = env, inherits = FALSE)
    return(if (is.atomic(x) && length(x) == cs$local) x)
  }
  for (ce in cs$envs) {
    if (exists(v, envir = ce, inherits = FALSE)) {
      return(get(v, envir = ce, inherits = FALSE))
    }
  }
  NULL
}

# `out` (NULL: not yet made) of length `n` with the rows `i` set to `v`, in
# the common type (as dplyr::if_else()).
case_scatter <- function(out, n, i, v, fn) {
  if (!length(v) %in% c(1L, length(i))) {
    abort_unsupported_construct(paste0("a ", fn, "() branch that is not one value per row"))
  }
  if (is.null(out)) {
    out <- vctrs::vec_init(vctrs::vec_ptype(v), n)
  } else {
    ptype <- vctrs::vec_ptype2(v, out)
    out <- vctrs::vec_cast(out, ptype)
    v <- vctrs::vec_cast(v, ptype)
  }
  if (length(i)) {
    out <- vctrs::vec_assign(out, i, v)
  }
  out
}

# Numeric functions -------------------------------------------------------

args_matrix <- function(args) {
  args <- lapply(args, as.numeric)
  n <- max(lengths(args))
  matrix(unlist(lapply(args, rep_len, n)), nrow = n)
}

# The numeric arguments of SUM, N, NMISS, MEAN, MIN and MAX as columns of one
# length (the columns of args_matrix()): the functions work column by column,
# in the order of the arguments, with the same operations per row as on the
# rows of the matrix.  No arguments: args_matrix() (its warning and error).
args_cols <- function(args) {
  args <- lapply(args, as.numeric)
  if (!length(args)) {
    args_matrix(args)
  }
  n <- max(lengths(args))
  lapply(args, rep_len, n)
}

# Arguments that are all single numbers that are not missing (row-wise code):
# the fast paths of SUM, MIN and MAX.
args_plain1 <- function(args) {
  if (!length(args)) {
    return(FALSE)
  }
  for (a in args) {
    if (!is.double(a) || length(a) != 1L || is.object(a) || is.na(a)) return(FALSE)
  }
  TRUE
}
# Arguments that are all single numbers, missing or not (N, NMISS).
args_num1 <- function(args) {
  if (!length(args)) {
    return(FALSE)
  }
  for (a in args) {
    if (!is.double(a) || length(a) != 1L || !is.null(attributes(a))) return(FALSE)
  }
  TRUE
}

#' @export
sas_f_sum <- function(...) {
  args <- list(...)
  # single numbers, none missing: the sum in argument order
  if (args_plain1(args)) {
    s <- args[[1L]]
    for (a in args[-1L]) {
      s <- s + a
    }
    if (is.finite(s) && (s == 0 || abs(s) >= sas_double_min)) {
      return(as.numeric(s))
    }
  }
  cols <- args_cols(args)
  n <- length(cols[[1L]])
  if (n == 0L) {
    return(numeric())
  }
  # sequential double sum in argument order; a missing argument counts as +0
  # for the sign of a zero result (SUM(., -0) is +0)
  none <- rep(TRUE, n)
  inf_arg <- rep(FALSE, n)
  out <- NULL
  for (v in cols) {
    m <- is.na(v)
    none <- none & m
    inf_arg <- inf_arg | is.infinite(v)
    v[m] <- 0
    out <- if (is.null(out)) v else out + v
  }
  out[none] <- 0
  # an addition that overflows is a data error in a SAS program (its NOTE,
  # _ERROR_, a missing result): not supported
  if (any(is.infinite(out) & !inf_arg)) {
    abort_unsupported("SUM or a sum statement whose addition overflows")
  }
  out[none] <- NA_real_
  # a sum below the smallest normal number is a zero of its sign
  out <- flush_subnormal(out)
  # all arguments missing: SUM(.A) is .A; mixed missing kinds are not supported
  idx <- which(none)
  if (length(idx)) {
    first <- cols[[1L]][idx]
    code <- sas_miss_code(first)
    for (v in cols[-1L]) {
      if (any(sas_miss_code(v[idx]) != code)) {
        abort_unsupported("SUM of different special missing values")
      }
    }
    special <- code != 1L
    out[idx[special]] <- first[special]
  }
  out
}
#' @export
sas_f_n <- function(...) {
  args <- list(...)
  # single numbers (row-wise code)
  if (args_num1(args)) {
    out <- 0
    for (a in args) {
      out <- out + !is.na(a)
    }
    return(out)
  }
  cols <- args_cols(args)
  length(cols) - as.numeric(rlang::exec(kit::pcountNA, !!!cols))
}
#' @export
sas_f_nmiss <- function(...) {
  args <- list(...)
  if (args_num1(args)) {
    out <- 0
    for (a in args) {
      out <- out + is.na(a)
    }
    return(out)
  }
  cols <- args_cols(args)
  as.numeric(rlang::exec(kit::pcountNA, !!!cols))
}
#' @export
sas_f_mean <- function(..., .at = NULL) {
  args <- list(...)
  # single numbers, none missing: the sum in argument order over their count
  if (args_plain1(args)) {
    s <- args[[1L]]
    zero <- s == 0
    for (a in args[-1L]) {
      s <- s + a
      zero <- zero && a == 0
    }
    if (is.finite(s)) {
      return(as.numeric(if (zero) args[[1L]] else s / length(args)))
    }
  }
  cols <- args_cols(args)
  n <- length(cols[[1L]])
  # sequential double sum of the non-missing arguments in argument order
  # (rowMeans accumulates in long double; MEAN(-0) is -0)
  s <- rep(NA_real_, n)
  first <- rep(NA_real_, n)
  cnt <- numeric(n)
  zero <- rep(TRUE, n)
  for (v in cols) {
    ok <- !is.na(v)
    one <- ok & cnt == 0
    more <- ok & cnt > 0
    first[one] <- v[one]
    s[one] <- v[one]
    s[more] <- s[more] + v[more]
    cnt <- cnt + ok
    zero <- zero & (!ok | v == 0)
  }
  out <- s / cnt
  # all values are zero: the result has the first non-missing argument's sign
  # (MEAN(-0, 0) is -0, MEAN(0, -0) is +0)
  z <- cnt > 0 & zero
  out[z] <- first[z]
  out[cnt == 0] <- NA_real_
  if (any(is.infinite(out))) {
    out <- mean_overflow(out, cols, args, .at)
  }
  out
}

# MEAN whose sum overflows: with two arguments an invalid argument (the NOTE,
# _ERROR_, the mathematical-operations NOTE and a missing result that is not
# counted as a generated missing value, sas_rt_mv_res()); with other numbers
# of arguments, or without a source position, not supported.
mean_overflow <- function(out, cols, args, .at) {
  inf <- is.infinite(out)
  if (!any(inf)) {
    return(out)
  }
  if (
    length(cols) != 2L || is.null(.at) || any(vapply(cols, function(v) any(is.infinite(v)), NA))
  ) {
    abort_unsupported("MEAN whose sum overflows", .at[1] %||% NULL)
  }
  note_invalid_arg("mean", NULL, .at, args, inf, math = TRUE)
  out[inf] <- NA_real_
  attr(out, "sasonr_inv") <- which(inf)
  out
}
# MIN and MAX: ties keep the first non-missing argument (its zero sign).
min_max <- function(args, max) {
  if (args_plain1(args)) {
    out <- args[[1L]]
    for (a in args[-1L]) {
      if (if (max) a > out else a < out) out <- a
    }
    return(as.numeric(out))
  }
  cols <- args_cols(args)
  # kit's parallel minimum and maximum skip missing values (special missing
  # values too) and keep the first of equal values (MIN(-0, 0) is -0); all
  # missing: a plain missing value
  out <- if (max) {
    rlang::exec(kit::fpmax, !!!cols, na.rm = TRUE)
  } else {
    rlang::exec(kit::fpmin, !!!cols, na.rm = TRUE)
  }
  out[is.na(out)] <- NA_real_
  out
}
#' @export
sas_f_min <- function(...) min_max(list(...), FALSE)
#' @export
sas_f_max <- function(...) min_max(list(...), TRUE)

fuzz_int <- function(x) {
  r <- round(x)
  ifelse(!is.na(x) & abs(x - r) < 1e-12 * pmax(1, abs(x)), r, x)
}

#' @export
sas_f_abs <- function(x) {
  x <- abs(x)
  x[is.na(x)] <- NA_real_ # special missing values give an ordinary missing
  x
}
#' @export
sas_f_sign <- function(x) {
  x <- sign(x)
  x[is.na(x)] <- NA_real_
  x
}
#' @export
sas_f_sqrt <- function(x, .at = NULL) {
  # invalid arguments: see fn_policy (log NOTE, _ERROR_)
  ifelse(!is.na(x) & x < 0, NA_real_, sqrt(pmax(x, 0)))
}
#' @export
sas_f_exp <- function(x, .at = NULL) {
  out <- exp(x)
  out[is.infinite(out)] <- NA_real_
  out
}
log_base <- function(x, f, name, .at) {
  bad <- !is.na(x) & x <= 0
  ifelse(bad, NA_real_, f(pmax(x, .Machine$double.xmin)))
}
#' @export
sas_f_log <- function(x, .at = NULL) log_base(x, log, "log", .at)
#' @export
sas_f_log10 <- function(x, .at = NULL) log_base(x, log10, "log10", .at)
#' @export
sas_f_log2 <- function(x, .at = NULL) {
  # powers of 2 give the exact exponent; other values log(x) * (1/log(2))
  log_base(
    x,
    function(v) {
      e <- log2(v)
      ifelse(e == round(e) & 2^round(e) == v, round(e), v * 0 + log(v) * (1 / log(2)))
    },
    "log2",
    .at
  )
}
#' @export
sas_f_mod <- function(a, b, .at = NULL) {
  r <- mod_int_scalar(a, b)
  if (!is.null(r)) {
    return(r)
  }
  n <- recycled_n(a, b)
  a <- rep_len(as.numeric(a), n)
  b <- rep_len(as.numeric(b), n)
  if (n == 0L) {
    return(numeric())
  }
  # Vectorized integer fast path: for finite integer pairs below 2^53 whose
  # product b * trunc(a / b) is also below 2^53, plain arithmetic equals the
  # fused multiply-add and needs no Dekker splitting or domain check.
  fast <- !is.na(a) &
    !is.na(b) &
    b != 0 &
    a == trunc(a) &
    b == trunc(b) &
    abs(a) < 2^53 &
    abs(b) < 2^53
  if (any(fast)) {
    af <- a[fast]
    bf <- b[fast]
    qq <- af / bf
    q <- trunc(qq)
    bq <- bf * q
    rf <- af - bq
    ok2 <- abs(bq) < 2^53 & !(qq == q & rf != 0)
    if (all(ok2)) {
      tol <- 1e-12 * pmax(abs(af), abs(bf), 1)
      near <- abs(rf) < tol | abs(abs(rf) - abs(bf)) < tol
      if (any(near)) {
        rf[near] <- 0
      }
      z <- which(rf == 0)
      if (length(z)) {
        rf[z] <- ifelse(af[z] < 0, -0, 0)
      }
      if (all(fast)) {
        return(rf)
      }
      out <- numeric(n)
      out[fast] <- rf
      slow <- which(!fast)
      out[slow] <- mod_vec_slow(a[slow], b[slow], .at)
      return(out)
    }
    fi <- which(fast)
    fast[fi[!ok2]] <- FALSE
    if (any(fast)) {
      rf <- rf[ok2]
      af <- af[ok2]
      bf <- bf[ok2]
      tol <- 1e-12 * pmax(abs(af), abs(bf), 1)
      near <- abs(rf) < tol | abs(abs(rf) - abs(bf)) < tol
      if (any(near)) {
        rf[near] <- 0
      }
      z <- which(rf == 0)
      if (length(z)) {
        rf[z] <- ifelse(af[z] < 0, -0, 0)
      }
      out <- numeric(n)
      out[fast] <- rf
      slow <- which(!fast)
      out[slow] <- mod_vec_slow(a[slow], b[slow], .at)
      return(out)
    }
  }
  mod_vec_slow(a, b, .at)
}

mod_vec_slow <- function(a, b, .at) {
  out <- mod_exact(a, b)
  zero <- !is.na(b) & b == 0
  if (any(zero & !is.na(a))) {
    note_invalid_arg("mod", NULL, .at, list(a, b), zero & !is.na(a))
  }
  out[zero] <- NA_real_
  # fuzz: a remainder within 1e-12 (relative) of 0 or of the divisor is 0
  tol <- 1e-12 * pmax(abs(a), abs(b), 1, na.rm = TRUE)
  near <- !is.na(out) & (abs(out) < tol | abs(abs(out) - abs(b)) < tol)
  # the fuzz also moves other remainders by a few ulps toward the decimal
  # result; only exact remainders are in the supported domain
  mod_domain_check("MOD", a, b, exact_only = TRUE, fuzz_zero = near)
  out[near] <- 0
  out <- fuzz_int(out)
  # a zero remainder of integer arguments has the sign of a (MOD(-1, 1) is -0),
  # otherwise it is +0
  z <- !is.na(out) & out == 0
  out[z] <- ifelse(a[z] < 0 & a[z] == trunc(a[z]) & b[z] == trunc(b[z]), -0, 0)
  out
}

# MOD of one pair of integers below 2^53 in magnitude whose product b * q
# (q = trunc(a / b)) is below 2^53 as well: b * q and a - b * q are then exact,
# so the plain arithmetic is the fused multiply-add of the vector path, and
# the steps below are those of sas_f_mod() for one value.  NULL for any other
# arguments and for a remainder outside the supported domain (the vector path
# fails loud there).
mod_int_scalar <- function(a, b) {
  if (
    length(a) != 1L ||
      length(b) != 1L ||
      !is.numeric(a) ||
      !is.numeric(b) ||
      is.na(a) ||
      is.na(b) ||
      b == 0 ||
      a != trunc(a) ||
      b != trunc(b) ||
      abs(a) >= 2^53 ||
      abs(b) >= 2^53
  ) {
    return(NULL)
  }
  a <- as.numeric(a)
  b <- as.numeric(b)
  qq <- a / b
  q <- trunc(qq)
  bq <- b * q
  if (abs(bq) >= 2^53) {
    return(NULL)
  }
  r <- a - bq
  if (qq == q && r != 0) {
    return(NULL)
  }
  tol <- 1e-12 * max(abs(a), abs(b), 1)
  if (abs(r) < tol || abs(abs(r) - abs(b)) < tol) {
    r <- 0
  }
  if (r == 0) {
    # computed, not written as the constants -0 and 0: the byte compiler may
    # keep one constant for both (identical(-0, 0) is TRUE)
    return(if (a < 0) -abs(r) else abs(r))
  }
  r
}
#' @export
sas_f_missing <- function(x) as.numeric(sas_is_missing(x))
#' @export
sas_f_coalesce <- function(...) {
  # the first argument that is not missing (special missing values are
  # missing); all missing: a plain missing value
  cols <- args_cols(list(...))
  out <- data.table::fcoalesce(cols)
  out[is.na(out)] <- NA_real_
  out
}

# Character functions -----------------------------------------------------

strip_both <- function(x) {
  if (is.character(x) && all(validUTF8(x))) {
    out <- stringi::stri_trim_both(x, "[^\\u0020]")
    attributes(out) <- attributes(x)
    return(out)
  }
  sub("^ +", "", chr_rtrim(x))
}

# STRIP: remove the blanks matched by `pattern` with stringi/stringr.  The
# result keeps the attributes of `x`, as sub() does.  A value that is not
# valid UTF-8 (a latin1 value, or invalid bytes, which must stay an error)
# takes the base function `base`.
remove_blanks <- function(x, pattern, base) {
  if (!is.character(x) || !all(validUTF8(x))) {
    return(base(x))
  }
  out <- if (identical(pattern, "\\A +| +\\z")) {
    stringi::stri_trim_both(x, "[^\\u0020]")
  } else {
    stringr::str_remove_all(x, pattern)
  }
  attributes(out) <- attributes(x)
  out
}

#' @export
sas_f_trim <- function(x) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("trim", sys.function(), list(x), chr = TRUE))
  }
  out <- chr_rtrim(as_sas_chr(x))
  out[!nzchar(out)] <- " "
  out
}
#' @export
sas_f_trimn <- function(x) chr_rtrim(as_sas_chr(x))
#' @export
sas_f_strip <- function(x) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("strip", sys.function(), list(x), chr = TRUE))
  }
  remove_blanks(as_sas_chr(x), "\\A +| +\\z", strip_both)
}
#' @export
sas_f_left <- function(x) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("left", sys.function(), list(x), chr = TRUE))
  }
  x <- as_sas_chr(x)
  s <- sub("^ +", "", x)
  paste0(s, strrep(" ", nchar(x) - nchar(s)))
}
#' @export
sas_f_right <- function(x) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("right", sys.function(), list(x), chr = TRUE))
  }
  x <- as_sas_chr(x)
  s <- chr_rtrim(x)
  paste0(strrep(" ", nchar(x) - nchar(s)), s)
}
#' @export
sas_f_upcase <- function(x) toupper(as_sas_chr(x))
#' @export
sas_f_lowcase <- function(x) tolower(as_sas_chr(x))
# CAT, CATS, CATT and CATX write a numeric item with BEST32. (whole numbers)
# or BEST12. without blanks; missing values are written ('.', 'A'; under
# OPTIONS MISSING=' ' nothing).
cat_num_text <- function(a) {
  a[!is.na(a) & a == 0] <- 0
  whole <- !is.na(a) & a == trunc(a)
  code <- sas_miss_code(a)
  miss <- !is.na(code)
  num <- !miss
  out <- character(length(a))
  out[miss] <- trimws(miss_text(code[miss]), "left")
  # BEST32. of whole numbers, BEST12. of values with decimals, decided value
  # by value: each value is written in its own format only, so whether a
  # value fails loud does not depend on the other values of the vector.
  big <- num & abs(a) >= 1e32
  tiny <- num & !whole & abs(a) < 1e-5
  # BEST32.: exact digits of a whole number below 1E32; the engine for the rest
  i32 <- which(whole & !big)
  out[i32] <- sprintf("%.0f", a[i32])
  via32 <- which(whole & big)
  t32 <- sas_fmt_best(a[via32], 32L)
  # BEST12. of the values with decimals (and of the whole numbers above 12
  # digits when some value has decimals)
  fi <- which(num & !whole & !tiny)
  # a value with decimals whose shortest exact text (at most 15 significant
  # digits) is longer than 12 characters is not written with BEST12.
  # (CATX('-', 123456789012.5) keeps every digit); the rule is not known
  if (length(fi)) {
    v <- a[fi]
    short <- rep(NA_character_, length(v))
    for (k in 1:15) {
      todo <- is.na(short)
      if (!any(todo)) {
        break
      }
      t <- sprintf("%.*g", k, v[todo])
      hit <- as.numeric(t) == v[todo]
      short[which(todo)[hit]] <- t[hit]
    }
    if (any(!is.na(short) & nchar(sprintf("%.15g", v)) > 12L & nchar(short) > 12L)) {
      abort_unsupported("CAT functions of a number with decimals and more than 12 digits")
    }
  }
  via12 <- sort(c(which(tiny), fi))
  t12 <- sas_fmt_best(a[via12], 12L)
  out[via32] <- strip_both(t32)
  out[via12] <- strip_both(t12)
  out
}

cat_item <- function(a, trim) if (is.numeric(a)) cat_num_text(a) else trim(a)

# The result buffer of CAT, CATS, CATT and CATX is as long as the target
# variable (`.len`; 200 for a new variable or a value used in an expression).
# A longer result is blank, with the buffer WARNING, the NOTE on the left-most
# argument that does not fit and _ERROR_ = 1.  After five WARNINGs from one
# call a NOTE says that further WARNINGs from it are suppressed; the NOTE on
# the argument is still written.
#
# When the target variable is one of the arguments (`.self`, as in
# t = cats(t, c)), CATS fills a 200-byte buffer and the assignment truncates
# the value; a longer result of CAT, CATT or CATX in that case is not
# supported.
cat_fit <- function(
  out,
  .len,
  fname = NULL,
  args = NULL,
  .at = NULL,
  trim = identity,
  .self = FALSE
) {
  if (is.null(.len)) {
    return(out)
  }
  if (isTRUE(.self)) {
    if (!identical(fname, "cats") && any(nchar(out) > .len)) {
      abort_unsupported(sprintf(
        "%s result longer than its target variable when the target is also an argument",
        toupper(fname %||% "cat")
      ))
    }
    .len <- 200L
  }
  if (.len > 200L && any(nchar(out) > 200L)) {
    abort_unsupported("CAT, CATS or CATT result longer than 200 characters")
  }
  if (isTRUE(.fn_state$chr_bytes) && !is.null(fname)) {
    long <- nchar(out) > 200L
    if (any(long)) {
      .fn_sink$error()
      out[long] <- ""
    }
    return(cat_fit_bytes(out, .len, fname, args, .at, trim))
  }
  long <- which(nchar(out) > .len)
  if (!length(long)) {
    return(out)
  }
  if (is.null(fname) || is.null(.at)) {
    # vectorised code (re-run row by row when _ERROR_ is set) or a value
    # without a call position: blank result and _ERROR_ only
    .fn_sink$error()
    out[long] <- ""
    return(out)
  }
  for (i in long) {
    v <- vapply(args, function(a) cat_item(a[min(i, length(a))], trim), "")
    argn <- which(cumsum(nchar(v)) > .len)[1]
    cat_overflow_log(fname, nchar(out[i]), .len, .at)
    note_invalid_arg(
      fname,
      argn,
      .at,
      lapply(args, function(a) a[min(i, length(a))]),
      NULL,
      numbered = TRUE,
      math = FALSE,
      trim = FALSE
    )
    out[i] <- ""
  }
  out
}

# The buffer WARNING of a CAT function call, written at most five times per
# call (the fifth time followed by a NOTE that further WARNINGs from the call
# are suppressed).
cat_overflow_log <- function(fname, n_correct, .len, .at) {
  rt <- .fn_sink$state()
  key <- paste(c(fname, .at), collapse = ":")
  k <- (rt$cat_warn[[key]] %||% 0L) + 1L
  rt$cat_warn[[key]] <- k
  if (k > 5L) {
    return(invisible())
  }
  rt$notes <- c(
    rt$notes,
    paste0(
      "WARNING: In a call to the ",
      toupper(fname),
      " function, the buffer allocated for the result was not long enough to contain ",
      "the concatenation of all the arguments. The correct result would contain ",
      n_correct,
      " characters, but the actual result might either be truncated to ",
      .len,
      " character(s) or be completely blank, depending on the calling environment. ",
      "The following note indicates the left-most argument that caused truncation."
    ),
    if (k == 5L) {
      sprintf("NOTE: Further warning from this call to %s will be suppressed.", toupper(fname))
    }
  )
  invisible()
}

# A target variable shorter than the result of CAT, CATS or CATT, for values
# with bytes outside ASCII (byte text, `out`): when the cut falls inside a
# multi-byte character the result is blank, with the buffer WARNING, the NOTE
# on the left-most argument that does not fit and _ERROR_ = 1.  A cut between
# characters is not supported.
cat_fit_bytes <- function(out, .len, fname, args, .at, trim) {
  short <- nchar(out) > .len
  if (!any(short)) {
    return(out)
  }
  n <- max(lengths(args))
  for (i in which(short)) {
    nxt <- utf8ToInt(substr(out[i], .len + 1L, .len + 1L))
    # (vectorised code has no call position for the NOTE: not supported)
    if (!(nxt >= 0x80 && nxt < 0xC0) || is.null(.at)) {
      abort_unsupported(sprintf(
        "%s with a result longer than its target variable (bytes outside ASCII)",
        toupper(fname)
      ))
    }
    v <- vapply(args, function(a) cat_item(a[min(i, length(a))], trim), "")
    argn <- which(cumsum(nchar(v)) > .len)[1]
    rt <- .fn_sink$state()
    rt$notes <- c(
      rt$notes,
      paste0(
        "WARNING: In a call to the ",
        toupper(fname),
        " function, the buffer allocated for the result was not long enough to contain ",
        "the concatenation of all the arguments. The correct result would contain ",
        nchar(out[i]),
        " characters, but the actual result might either be truncated to ",
        .len,
        " character(s) or be completely blank, depending on the calling environment. ",
        "The following note indicates the left-most argument that caused truncation."
      )
    )
    note_invalid_arg(
      fname,
      argn,
      .at,
      lapply(args, function(a) chr_from_bytes(a[min(i, length(a))], fname)),
      NULL,
      numbered = TRUE,
      math = FALSE
    )
    out[i] <- ""
  }
  out
}
#' @export
sas_f_cats <- function(..., .at = NULL, .len = NULL, .self = FALSE) {
  if (chr_any_wide(...)) {
    return(chr_bytes_call(
      "cats",
      sys.function(),
      c(list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  cat_fit(
    rlang::exec(paste0, !!!lapply(list(...), cat_item, trim = strip_both)),
    .len,
    "cats",
    list(...),
    .at,
    strip_both,
    .self
  )
}
#' @export
sas_f_catt <- function(..., .at = NULL, .len = NULL, .self = FALSE) {
  if (chr_any_wide(...)) {
    return(chr_bytes_call(
      "catt",
      sys.function(),
      c(list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  cat_fit(
    rlang::exec(paste0, !!!lapply(list(...), cat_item, trim = chr_rtrim)),
    .len,
    "catt",
    list(...),
    .at,
    chr_rtrim,
    .self
  )
}
#' @export
sas_f_cat <- function(..., .at = NULL, .len = NULL, .self = FALSE) {
  if (chr_any_wide(...)) {
    return(chr_bytes_call(
      "cat",
      sys.function(),
      c(list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  cat_fit(
    rlang::exec(paste0, !!!lapply(list(...), cat_item, trim = identity)),
    .len,
    "cat",
    list(...),
    .at,
    identity,
    .self
  )
}
#' @export
sas_f_catx <- function(sep, ..., .at = NULL, .len = 200L, .self = FALSE) {
  if (chr_any_wide(sep, ...)) {
    return(chr_bytes_call(
      "catx",
      sys.function(),
      c(list(sep), list(...), list(.at = .at, .len = .len, .self = .self)),
      chr = TRUE
    ))
  }
  args <- list(...)
  # numeric items: BEST32. without blanks (missing values are written, not
  # skipped: '.', 'A'); only blank character items are skipped
  parts <- lapply(args, cat_item, trim = strip_both)
  n <- max(lengths(parts), length(sep))
  if (n == 0L) {
    return(character())
  }
  parts <- lapply(parts, function(p) if (length(p) == n) p else rep_len(p, n))
  scalar_sep <- length(sep) == 1L
  if (!scalar_sep && length(sep) != n) {
    sep <- rep_len(sep, n)
  }
  # the checks of the previous row-wise code, row by row: an invalid
  # separator stops at its row, an invalid buffer length at the first row
  bad_sep <- if (is.character(sep)) which(is.na(sep)) else 1L
  stop_at <- if (length(bad_sep)) bad_sep[1L] else n + 1L
  if (stop_at == 1L) {
    stop("invalid 'collapse' argument", call. = FALSE)
  }
  if (length(.len) == 0L) {
    stop("argument is of length zero", call. = FALSE)
  }
  if (length(.len) > 1L) {
    stop("the condition has length > 1", call. = FALSE)
  }
  if (is.na(.len)) {
    stop("missing value where TRUE/FALSE needed", call. = FALSE)
  }
  rows <- seq_len(stop_at - 1L)
  # the non-blank items joined by the separator, item by item over all rows
  if (length(parts) == 0L) {
    out <- character(n)
  } else if (all(vapply(parts, function(p) !anyNA(p) && all(nzchar(p)), TRUE))) {
    if (length(parts) == 1L) {
      out <- parts[[1L]]
    } else if (scalar_sep) {
      out <- rlang::exec(paste, !!!parts, sep = sep)
    } else {
      inter <- vector("list", 2L * length(parts) - 1L)
      for (j in seq_along(parts)) {
        inter[[2L * j - 1L]] <- parts[[j]]
        if (j < length(parts)) inter[[2L * j]] <- sep
      }
      out <- rlang::exec(paste0, !!!inter)
    }
  } else {
    out <- character(n)
    started <- logical(n)
    for (p in parts) {
      k <- nzchar(p)
      both <- k & started
      if (any(both)) {
        out[both] <- paste0(out[both], if (scalar_sep) sep else sep[both], p[both])
      }
      first <- k & !started
      if (any(first)) {
        out[first] <- paste0(p[first]) # a missing item is written "NA"
      }
      started <- started | k
    }
  }
  nch_type <- if (isTRUE(.fn_state$chr_bytes)) "chars" else "bytes"
  over <- if (stop_at > n) {
    which(nchar(out, type = nch_type) > .len)
  } else {
    rows[nchar(out[rows], type = nch_type) > .len]
  }
  if (length(over)) {
    if (isTRUE(.self)) {
      abort_unsupported(
        "CATX result longer than its target variable when the target is also an argument"
      )
    }
    sep_over <- if (scalar_sep) rep_len(sep, length(over)) else sep[over]
    # the buffer is too short: blank result, WARNING, NOTE and _ERROR_; the
    # left-most argument that does not fit (the separator counts before every
    # item but the first kept one)
    cum <- numeric(length(over))
    kept <- integer(length(over))
    argn <- rep(NA_integer_, length(over))
    for (j in seq_along(parts)) {
      v <- parts[[j]][over]
      k <- nzchar(v)
      kept <- kept + k
      cum <- cum + ifelse(k, nchar(v), 0L) + ifelse(k & kept > 1L, nchar(sep_over), 0L)
      argn[which(is.na(argn) & cum > .len)] <- j + 1L
    }
    lens <- nchar(out[over])
    # one WARNING and NOTE per row, in row order (log lines)
    for (r in seq_along(over)) {
      i <- over[r]
      cat_overflow_log("catx", lens[r], .len, .at)
      note_invalid_arg(
        "catx",
        argn[r],
        .at,
        lapply(
          c(list(sep_over[r]), lapply(args, function(a) a[min(i, length(a))])),
          chr_from_bytes,
          "catx"
        ),
        NULL,
        numbered = TRUE,
        math = FALSE,
        trim = FALSE
      )
    }
    out[over] <- ""
  }
  if (stop_at <= n) {
    stop("invalid 'collapse' argument", call. = FALSE)
  }
  out
}
#' @export
sas_f_substr <- function(x, pos, len = NULL, .at = NULL) substr_impl(x, pos, len, .at, "substr")
# KSUBSTR(x, pos <, len>): positions and length in characters; n is the length
# of x (trailing blanks included); the result has the length of x.
#   - pos or len of magnitude 1E300 or more: "Invalid argument to function
#     KSUBSTR(args)", _ERROR_ = 1, blank result.
#   - pos (truncated) missing (any kind), < 1 or > n: "Argument 2 to function
#     KSUBSTR(args) ... is invalid.", _ERROR_ = 1, blank result.
#   - len missing (any kind): "Argument 3 ... is invalid.", _ERROR_ = 1, blank.
#   - len <= 0: "ERROR: Argument three to KSUBSTR is invalid. The value must be
#     greater than zero." then the Argument 3 NOTE, _ERROR_ = 1, blank.
#   - len (truncated) past the end of x: the rest of x, no NOTE.
# Not supported (fail loud): an argument of magnitude between 32767 and 1E300;
# len between 0 and 1; an invalid pos together with an invalid or huge len (or
# a huge pos with an invalid len); a value with bytes outside ASCII whose pos
# or len is invalid or past the end.
#' @export
sas_f_ksubstr <- function(x, pos, len = NULL, .at = NULL) {
  x <- as_sas_chr(x)
  m <- max(length(x), length(pos), length(len))
  x <- rep_len(x, m)
  pos <- rep_len(as.numeric(pos), m)
  has_len <- !is.null(len)
  len <- if (has_len) rep_len(as.numeric(len), m) else rep(NA_real_, m)
  wide <- chr_wide(x) & !is.na(x)
  if (any(wide)) {
    x[wide] <- chr_utf8(x[wide])
  }
  n <- nchar(x, type = "chars")
  huge_p <- !is.na(pos) & abs(pos) >= 1e300
  huge_l <- has_len & !is.na(len) & abs(len) >= 1e300
  mid <- (!is.na(pos) & abs(pos) > 32767 & !huge_p) |
    (has_len & !is.na(len) & abs(len) > 32767 & !huge_l)
  p <- trunc(pos)
  bad_p <- !huge_p & (is.na(p) | p < 1 | p > n)
  miss_l <- has_len & is.na(len)
  neg_l <- has_len & !is.na(len) & !huge_l & len <= 0
  bad_l <- miss_l | neg_l
  frac_l <- has_len & !is.na(len) & len > 0 & len < 1
  over <- !bad_p & !huge_p & has_len & !bad_l & !huge_l & p + trunc(len) - 1 > n
  if (any(mid | frac_l | (bad_p & (bad_l | huge_l)) | (huge_p & bad_l))) {
    abort_unsupported("KSUBSTR with these position and length arguments")
  }
  if (any(wide & (bad_p | bad_l | huge_p | huge_l | over))) {
    abort_unsupported(
      "KSUBSTR with an invalid position or length for a value with bytes outside ASCII"
    )
  }
  args <- if (has_len) list(x, pos, len) else list(x, pos)
  huge <- huge_p | huge_l
  if (any(huge)) {
    note_invalid_arg("ksubstr", NULL, .at, args, huge, math = FALSE)
  }
  if (any(bad_p)) {
    note_invalid_arg("ksubstr", 2L, .at, args, bad_p, numbered = TRUE, math = FALSE)
  }
  bad_l <- bad_l & !bad_p & !huge_p
  if (any(neg_l & bad_l)) {
    .fn_sink$error(
      "ERROR: Argument three to KSUBSTR is invalid. The value must be greater than zero."
    )
  }
  if (any(bad_l)) {
    note_invalid_arg("ksubstr", 3L, .at, args, bad_l, numbered = TRUE, math = FALSE)
  }
  ok <- !(huge | bad_p | bad_l)
  end <- if (has_len) pmin(p + trunc(len) - 1, n) else n
  out <- character(m)
  out[ok] <- substr(x[ok], p[ok], end[ok])
  out
}

# SUBSTR counts positions and lengths in bytes (a UTF-8 session).  ASCII
# values: one byte per character.
substr_impl <- function(x, pos, len, .at, fname) {
  # one plain ASCII value and valid whole-row arguments (row-wise code): the
  # part of the value, without the checks of the general case below
  if (
    is.numeric(pos) &&
      length(pos) == 1L &&
      !is.na(pos) &&
      (is.null(len) || (is.numeric(len) && length(len) == 1L && !is.na(len))) &&
      chr_ascii1(x)
  ) {
    n <- nchar(x)
    p <- trunc(pos)
    if (p >= 1 && p <= n) {
      if (is.null(len)) {
        return(substr(x, p, n))
      }
      l <- trunc(len)
      if (l > 0 && p + l - 1 <= n) {
        return(substr(x, p, p + l - 1))
      }
    }
  }
  x <- as_sas_chr(x)
  m <- max(length(x), length(pos), length(len))
  x <- rep_len(x, m)
  wide <- chr_wide(x) & !is.na(x)
  if (any(wide)) {
    x[wide] <- chr_utf8(x[wide])
  }
  n <- nchar(x, type = if (fname == "substr") "bytes" else "chars")
  pos <- rep_len(trunc(pos), m)
  # a position or length from 2^31 up to 1E300 stops SAS with an abnormal
  # error: not supported
  mid <- function(v) !is.na(v) & abs(v) >= 2^31 & abs(v) < 1e300
  if (any(mid(pos)) || (!is.null(len) && any(mid(as.numeric(len))))) {
    abort_unsupported(sprintf("%s with a position or length of 2^31 or more", toupper(fname)))
  }
  bad_pos <- is.na(pos) | pos < 1 | pos > n
  bad_len <- rep(FALSE, m)
  if (is.null(len)) {
    end <- n
  } else {
    len <- rep_len(trunc(len), m)
    # a nonpositive or missing length returns the remainder (a NOTE: invalid argument)
    bad_len <- !bad_pos & (is.na(len) | len <= 0 | pos + len - 1 > n)
    end <- ifelse(is.na(len) | len <= 0, n, pmin(pos + len - 1, n))
  }
  if (any(bad_len)) {
    note_invalid_arg(fname, 3L, .at)
  }
  if (any(bad_pos)) {
    note_invalid_arg(fname, 2L, .at)
  }
  out <- character(m)
  byte_cut <- fname == "substr" & wide & !bad_pos
  chr_cut <- !bad_pos & !byte_cut
  out[chr_cut] <- substr(x[chr_cut], pos[chr_cut], end[chr_cut])
  if (any(byte_cut)) {
    v <- chr_bytes_back(substr(chr_bytes_view(x[byte_cut]), pos[byte_cut], end[byte_cut]))
    # a start or end inside a multi-byte character leaves bytes that are not a
    # character: not supported
    cut <- !validUTF8(v)
    if (any(cut)) {
      i <- which(cut)[1L]
      abort_unsupported(sprintf(
        "SUBSTR from byte %d to byte %d inside a multi-byte character",
        as.integer(pos[byte_cut][i]),
        as.integer(end[byte_cut][i])
      ))
    }
    out[byte_cut] <- v
  }
  # an invalid position returns blank (a NOTE: invalid argument)
  out
}
#' @export
# Left-hand SUBSTR: replace part of a character variable in place.  An invalid
# position is a SAS data error (the variable keeps its value); a replacement
# shorter than the target window is padded with blanks, a longer one is cut to
# the room that remains.
#' @export
sas_rt_substr_assign <- function(x, pos, len = NULL, value, .at = NULL) {
  x <- as_sas_chr(x)
  value <- as_sas_chr(value)
  # values with bytes outside ASCII: not supported
  if (any(chr_wide(x) | chr_wide(value), na.rm = TRUE)) {
    abort_unsupported("SUBSTR on the left of = with a value that has bytes outside ASCII")
  }
  m <- max(length(x), length(pos), length(value), if (is.null(len)) 1L else length(len))
  x <- rep_len(x, m)
  value <- rep_len(value, m)
  pos <- rep_len(trunc(pos), m)
  n <- nchar(x)
  bad <- is.na(pos) | pos < 1 | pos > n
  if (any(bad)) {
    note_invalid_arg("substr", 2L, .at)
  }
  if (is.null(len)) {
    fill <- n - pos + 1L
  } else {
    len <- rep_len(trunc(len), m)
    bad_len <- !bad & (is.na(len) | len < 0)
    if (any(bad_len)) {
      note_invalid_arg("substr", 3L, .at)
    }
    fill <- ifelse(is.na(len), n - pos + 1L, pmin(len, n - pos + 1L))
  }
  fill[bad] <- 0L
  fill <- pmax(0L, fill)
  out <- x
  for (i in seq_len(m)) {
    if (is.na(fill[i]) || fill[i] <= 0L) {
      next
    }
    p <- pos[i]
    rep_txt <- substr(value[i], 1L, fill[i])
    pad <- fill[i] - nchar(rep_txt)
    if (pad > 0L) {
      rep_txt <- paste0(rep_txt, strrep(" ", pad))
    }
    out[i] <- paste0(substr(x[i], 1L, p - 1L), rep_txt, substr(x[i], p + fill[i], n[i]))
  }
  out
}

#' @export
# EXIST(member <, type>): 1 when the member exists, 0 otherwise.  WORK and
# SASHELP are the libraries sasonr knows (R/sashelp.R).  The type argument is a
# member type: 'DATA' is supported, an explicit 'ANY' is not a valid member type
# and gives 0, and any other type fails loud because it is not supported.
#' @export
sas_f_exist <- function(name, type = NULL, .work = NULL, .at = NULL) {
  n <- max(length(name), if (is.null(type)) 1L else length(type))
  nm <- rep_len(as_sas_chr(name), n)
  ty <- if (is.null(type)) {
    rep_len(NA_character_, n)
  } else {
    rep_len(toupper(trimws(as_sas_chr(type))), n)
  }
  vapply(seq_len(n), function(i) sas_exist_one(nm[i], ty[i], .work, .at), 0)
}

sas_exist_one <- function(nm, type, .work, .at) {
  nm <- trimws(nm)
  if (is.na(nm) || !nzchar(nm)) {
    abort_unsupported("EXIST() of a missing or blank member name (not supported)")
  }
  # an explicit TYPE='ANY' is not a valid member type: EXIST returns 0
  if (!is.na(type) && identical(type, "ANY")) {
    return(0)
  }
  if (!is.na(type) && !identical(type, "DATA")) {
    abort_unsupported(paste0("EXIST() with TYPE='", type, "' (only DATA is supported)"))
  }
  dot <- regexpr("\\.", nm)
  if (dot > 0) {
    lib <- tolower(substr(nm, 1L, dot - 1L))
    mem <- substr(nm, dot + 1L, nchar(nm))
  } else {
    lib <- "work"
    mem <- nm
  }
  mem <- tolower(trimws(mem))
  if (!nzchar(mem)) {
    abort_unsupported("EXIST() with an empty member name (not supported)")
  }
  if (lib %in% c("work", "w")) {
    if (is.null(.work)) {
      abort_unsupported("EXIST() outside a DATA step environment")
    }
    return(as.numeric(mem %in% tolower(work_view_names(.work))))
  }
  if (lib == "sashelp") {
    # a member missing from the SASHELP directory may still be a SASHELP
    # member: only a member found there answers (1)
    if (sashelp_has(mem)) {
      return(1)
    }
    abort_unsupported(paste0(
      "EXIST('SASHELP.",
      toupper(mem),
      "'): the member is not in the SASHELP directory ",
      "(EXIST cannot tell whether it is a SASHELP member)"
    ))
  }
  abort_unsupported(paste0(
    "EXIST('",
    toupper(lib),
    ".",
    toupper(mem),
    "') for a library other than WORK or SASHELP (not supported)"
  ))
}

#' @export
sas_f_index <- function(x, s) {
  if (chr_any_wide(x, s)) {
    return(chr_bytes_call("index", sys.function(), list(x, s)))
  }
  ab <- recycle2(as_sas_chr(x), s)
  # one fixed search per distinct excerpt
  a <- ab[[1]]
  out <- rep(NA_real_, length(a))
  g <- vctrs::vec_group_loc(ab[[2]])
  for (j in seq_along(g$loc)) {
    i <- g$loc[[j]]
    out[i] <- regexpr(g$key[j], a[i], fixed = TRUE)
  }
  as.numeric(pmax(out, 0))
}
#' @export
sas_f_indexc <- function(x, ...) {
  if (chr_any_wide(x, ...)) {
    return(chr_bytes_call("indexc", sys.function(), list(x, ...)))
  }
  # the characters of all excerpts form one set (INDEXC(source, excerpt-1,
  # ..., excerpt-n)); the first character of the source in the set, 0 when
  # none: one regular-expression character class (every character written
  # as its code point) per distinct set of excerpts.  A missing value is one
  # character of its own (a missing source is found only in a set with a
  # missing excerpt).
  ab <- rlang::exec(recycle_n, as_sas_chr(x), !!!lapply(list(...), as_sas_chr))
  n <- length(ab[[1L]])
  out <- numeric(n)
  if (n == 0L || length(ab) < 2L) {
    return(out)
  }
  na_ch <- "\ufdd0"
  if (anyNA(unlist(ab))) {
    if (any(grepl(na_ch, unlist(ab), fixed = TRUE))) {
      abort_unsupported("INDEXC of a missing value together with the character U+FDD0")
    }
    ab <- lapply(ab, function(v) {
      v[is.na(v)] <- na_ch
      v
    })
  }
  ex <- ab[-1L]
  loc <- if (all(lengths(list(...)) == 1L)) {
    list(seq_len(n))
  } else {
    vctrs::vec_group_loc(vctrs::new_data_frame(
      stats::setNames(ex, paste0("e", seq_along(ex))),
      n = n
    ))$loc
  }
  for (i in loc) {
    cp <- unique(utf8ToInt(paste(vapply(ex, `[[`, "", i[1L]), collapse = "")))
    if (!length(cp)) {
      next
    }
    cls <- paste0("[", paste0("\\x{", sprintf("%x", cp), "}", collapse = ""), "]")
    k <- stringi::stri_locate_first_regex(ab[[1L]][i], cls)[, 1L]
    k[is.na(k)] <- 0L
    out[i] <- k
  }
  out
}
#' @export
sas_f_length <- function(x) {
  # one plain ASCII value (row-wise code): its characters without trailing
  # blanks, at least 1
  if (chr_ascii1(x)) {
    n <- chr_ascii1_rtrim_n(x)
    return(as.numeric(if (n < 1L) 1L else n))
  }
  n <- chr_bytes(chr_rtrim(as_sas_chr(x)))
  as.numeric(pmax(n, 1L))
}
#' @export
sas_f_lengthn <- function(x) as.numeric(chr_bytes(chr_rtrim(as_sas_chr(x))))
# Number of characters without trailing blanks; 0 for a blank value.
#' @export
sas_f_klength <- function(x) {
  s <- chr_rtrim(as_sas_chr(x))
  wide <- chr_wide(s)
  if (any(wide)) {
    s[wide] <- chr_utf8(s[wide])
  }
  as.numeric(nchar(s, type = "chars"))
}
#' @export
sas_f_tranwrd <- function(x, from, to) {
  if (chr_any_wide(x, from, to)) {
    return(chr_bytes_call("tranwrd", sys.function(), list(x, from, to), chr = TRUE))
  }
  a <- recycle_n(as_sas_chr(x), from, to)
  # a target of zero length (not a SAS value) is an error, as before
  if (length(a[[1L]]) && any(!nzchar(a[[2L]]), na.rm = TRUE)) {
    stop("zero-length pattern", call. = FALSE)
  }
  # a replacement of zero length (TRIMN of a blank value) is one blank
  to <- a[[3L]]
  empty <- !is.na(to) & !nzchar(to)
  to[empty] <- " "
  # every row at once: each occurrence of the row's target, left to right and
  # without overlaps, becomes the row's replacement (blanks kept on both); a
  # missing argument gives a missing result where it matters, as gsub() did
  # (a missing replacement leaves a value without the target unchanged)
  stringi::stri_replace_all_fixed(a[[1L]], a[[2L]], to)
}
#' @export
sas_f_coalescec <- function(...) {
  parts <- lapply(list(...), as_sas_chr)
  n <- max(lengths(parts))
  parts <- lapply(parts, rep_len, n)
  # every argument is text
  bad <- which(!vapply(parts, is.character, TRUE))
  if (length(bad) && n > 0L) {
    rlang::abort(
      sprintf("COALESCEC: argument %d is not text (%s).", bad[1L], typeof(parts[[bad[1L]]])),
      class = c("sasonr_argument_error", "sasonr_error")
    )
  }
  # the first argument that is not blank, else ""
  out <- character(n)
  todo <- seq_len(n)
  for (v in parts) {
    if (!length(todo)) {
      break
    }
    hit <- nzchar(chr_rtrim(v[todo]))
    out[todo[hit]] <- v[todo[hit]]
    todo <- todo[!hit]
  }
  out
}
rev_bytes_vec <- function(s, lens) {
  total <- sum(as.numeric(lens))
  if (total <= 6.4e7) {
    rev_big <- rawToChar(rev(charToRaw(paste0(s, collapse = ""))))
    Encoding(rev_big) <- "bytes"
    rlens <- rev(lens)
    ends <- cumsum(rlens)
    starts <- ends - rlens + 1L
    return(rev(substring(rev_big, starts, ends)))
  }
  out <- character(length(s))
  i <- 1L
  n <- length(s)
  while (i <= n) {
    acc <- 0
    j <- i
    while (j <= n && (j == i || acc + lens[j] <= 6.4e7)) {
      acc <- acc + lens[j]
      j <- j + 1L
    }
    idx <- i:(j - 1L)
    rev_big <- rawToChar(rev(charToRaw(paste0(s[idx], collapse = ""))))
    Encoding(rev_big) <- "bytes"
    rlens <- rev(lens[idx])
    ends <- cumsum(rlens)
    starts <- ends - rlens + 1L
    out[idx] <- rev(substring(rev_big, starts, ends))
    i <- j
  }
  out
}

#' @export
sas_f_reverse <- function(x) {
  if (chr_any_wide(x)) {
    return(chr_bytes_call("reverse", sys.function(), list(x), chr = TRUE))
  }
  s <- as_sas_chr(x)
  if (!length(s)) {
    return(character())
  }
  out <- s
  if (any(chr_wide(s))) {
    raw_s <- iconv(s, from = "UTF-8", to = "ISO-8859-1")
    Encoding(raw_s) <- "bytes"
    lens <- nchar(raw_s, type = "bytes")
    nz <- which(!is.na(raw_s) & lens > 1L)
    if (length(nz)) {
      rev_b <- rev_bytes_vec(raw_s[nz], lens[nz])
      Encoding(rev_b) <- "latin1"
      out[nz] <- iconv(rev_b, from = "ISO-8859-1", to = "UTF-8")
    }
    return(out)
  }
  lens <- nchar(s, type = "bytes")
  nz <- which(!is.na(s) & lens > 1L)
  if (length(nz)) {
    out[nz] <- rev_bytes_vec(s[nz], lens[nz])
  }
  out
}

# Dates and times (SAS dates count days from 1960-01-01) ------------------

sas_epoch <- as.Date("1960-01-01")
month_abb <- c("JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC")

#' Convert a date/time/datetime literal body to its SAS numeric value
#' @keywords internal
sas_parse_dt_literal <- function(text, kind) {
  text <- trimws(text)
  parse_date <- function(s) {
    m <- regmatches(s, regexec("^([0-9]{1,2})([A-Za-z]{3})([0-9]{2}|[0-9]{4})$", s))[[1]]
    if (length(m) == 0) {
      return(NA_real_)
    }
    mon <- match(toupper(m[3]), month_abb)
    yr <- as.integer(m[4])
    if (nchar(m[4]) == 2) {
      yr <- if (yr < 40) 2000L + yr else 1900L + yr
    }
    d <- tryCatch(
      as.Date(sprintf("%04d-%02d-%02d", yr, mon, as.integer(m[2]))),
      error = function(e) NA
    )
    as.numeric(d - sas_epoch)
  }
  parse_time <- function(s) {
    parts <- as.numeric(strsplit(s, ":", fixed = TRUE)[[1]])
    if (length(parts) < 2 || length(parts) > 3 || anyNA(parts)) {
      return(NA_real_)
    }
    if (length(parts) == 2) {
      parts <- c(parts, 0)
    }
    sum(parts * c(3600, 60, 1))
  }
  switch(
    kind,
    date = parse_date(text),
    time = parse_time(text),
    datetime = {
      k <- regexpr(":", text, fixed = TRUE)
      if (k < 0) {
        return(NA_real_)
      }
      parse_date(substr(text, 1L, k - 1L)) * 86400 + parse_time(substring(text, k + 1L))
    },
    NA_real_
  )
}

to_date <- function(x) sas_epoch + floor(x)

# SAS calendar ------------------------------------------------------------------
#
# Proleptic Gregorian calendar, except that the years divisible by 4000 have
# no 29 February (DAY('31DEC20000'd) is 31; R's Date would be 5 days
# off).  `g` counts Gregorian days from 1960-01-01; SAS day = g minus the
# skipped 29 Februaries before it.
greg_days <- function(y, m, d) {
  y <- y - (m <= 2)
  era <- floor(y / 400)
  yoe <- y - era * 400
  mp <- (m + 9) %% 12
  doy <- floor((153 * mp + 2) / 5) + d - 1
  doe <- yoe * 365 + floor(yoe / 4) - floor(yoe / 100) + doy
  era * 146097 + doe - 719468 + 3653
}
greg_civil <- function(g) {
  z <- g - 3653 + 719468
  era <- floor(z / 146097)
  doe <- z - era * 146097
  yoe <- floor((doe - floor(doe / 1460) + floor(doe / 36524) - floor(doe / 146096)) / 365)
  doy <- doe - (365 * yoe + floor(yoe / 4) - floor(yoe / 100))
  mp <- floor((5 * doy + 2) / 153)
  d <- doy - floor((153 * mp + 2) / 5) + 1
  m <- ifelse(mp < 10, mp + 3, mp - 9)
  list(y = yoe + era * 400 + (m <= 2), m = m, d = d)
}
skip4000_g <- greg_days(c(4000, 8000, 12000, 16000, 20000), 3, 1)
skip4000_sas <- skip4000_g - seq_along(skip4000_g)
sas_day_to_greg <- function(d) {
  if (!any(d >= skip4000_sas[1L], na.rm = TRUE)) d else d + findInterval(d, skip4000_sas)
}
greg_to_sas_day <- function(g) {
  if (!any(g >= skip4000_g[1L], na.rm = TRUE)) g else g - findInterval(g, skip4000_g)
}

# One field of civil(); each computes only what it needs (the weekday needs
# no calendar).
date_part <- function(x, what) {
  if (what == "wday") {
    out <- as.numeric((floor(as.numeric(x)) + 5) %% 7 + 1) # 1 = Sunday
    out[is.na(x)] <- NA_real_
    return(out)
  }
  # the Gregorian day of the SAS calendar (sas_day_to_greg()) as a data.table
  # IDate (days from 1970-01-01, an integer); days beyond the integer range
  # and infinite days (where an IDate does not exist) take the calendar
  # arithmetic of greg_civil()
  g <- sas_day_to_greg(floor(as.numeric(x)))
  out <- rep(NA_real_, length(g))
  near <- !is.na(g) & abs(g) < 2e9
  ok <- which(near)
  if (length(ok)) {
    d <- structure(as.integer(g[ok] - 3653), class = c("IDate", "Date"))
    out[ok] <- switch(
      what,
      year = data.table::year(d),
      month = data.table::month(d),
      day = data.table::mday(d)
    )
  }
  far <- which(!is.na(g) & !near)
  if (length(far)) {
    out[far] <- greg_civil(g[far])[[switch(what, year = "y", month = "m", day = "d")]]
  }
  out
}
from_ymd <- function(y, m, d) {
  n <- max(length(y), length(m), length(d))
  if (length(y) != n || !is.double(y)) {
    y <- rep_len(as.numeric(y), n)
  }
  if (length(m) != n || !is.double(m)) {
    m <- rep_len(as.numeric(m), n)
  }
  if (length(d) != n || !is.double(d)) {
    d <- rep_len(as.numeric(d), n)
  }
  ok <- !is.na(y) & !is.na(m) & !is.na(d) & abs(y) < 1e6 & m >= 1 & m <= 12 & d >= 1
  if (!any(ok)) {
    return(rep(NA_real_, n))
  }
  if (all(ok)) {
    ok <- y == trunc(y) & m == trunc(m) & d == trunc(d)
    leap <- (y %% 4 == 0 & y %% 100 != 0) | (y %% 400 == 0 & y %% 4000 != 0)
    dim <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[m] + (m == 2 & leap)
    ok <- ok & d <= dim
    if (all(ok)) {
      return(greg_to_sas_day(greg_days(y, m, d)))
    }
    out <- rep(NA_real_, n)
    if (any(ok)) {
      out[ok] <- greg_to_sas_day(greg_days(y[ok], m[ok], d[ok]))
    }
    return(out)
  }
  ok[ok] <- y[ok] == trunc(y[ok]) & m[ok] == trunc(m[ok]) & d[ok] == trunc(d[ok])
  out <- rep(NA_real_, n)
  if (!any(ok)) {
    return(out)
  }
  leap <- (y %% 4 == 0 & y %% 100 != 0) | (y %% 400 == 0 & y %% 4000 != 0)
  dim <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[pmin(pmax(m, 1), 12)] + (m == 2 & leap)
  ok <- ok & d <= dim
  if (any(ok)) {
    out[ok] <- greg_to_sas_day(greg_days(y[ok], m[ok], d[ok]))
  }
  out
}
days_in_month <- function(y, m) {
  leap <- (y %% 4 == 0 & y %% 100 != 0) | (y %% 400 == 0 & y %% 4000 != 0)
  c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[m] + (m == 2 & leap)
}

#' @export
sas_f_mdy <- function(m, d, y, .at = NULL) {
  out <- mdy_fast(m, d, y)
  if (is.null(out)) mdy_general(m, d, y) else out
}

# MDY of years 1582-3999 (two-digit years through the window) with
# lubridate::make_date(), which gives a missing value for an invalid date as
# from_ymd() does; the other rows go to mdy_general().  NULL when the
# arguments are not double vectors of one length (or length 1), and for
# fewer than 8 values (where the fixed cost of make_date() is larger than the
# arithmetic of mdy_general()).
mdy_fast <- function(m, d, y) {
  n <- max(length(m), length(d), length(y))
  if (!is.double(m) || !is.double(d) || !is.double(y) || n < 8L) {
    return(NULL)
  }
  if (length(m) != n) {
    if (length(m) != 1L) {
      return(NULL)
    }
    m <- rep_len(m, n)
  }
  if (length(d) != n) {
    if (length(d) != 1L) {
      return(NULL)
    }
    d <- rep_len(d, n)
  }
  if (length(y) != n) {
    if (length(y) != 1L) {
      return(NULL)
    }
    y <- rep_len(y, n)
  }
  # one pass per argument; a missing value makes the range NA
  ry <- range(y)
  rm <- range(m)
  rd <- range(d)
  if (
    !anyNA(c(ry, rm, rd)) &&
      ry[1L] >= 0 &&
      ry[2L] < 4000 &&
      rm[1L] >= 1 &&
      rm[2L] < 13 &&
      rd[1L] >= 1 &&
      rd[2L] < 32
  ) {
    # all arguments positive: truncation is the floor
    yi <- as.integer(y)
    if (ry[1L] < 100) {
      yi <- yi + (yi < 100L) * (1900L + 100L * (yi < 40L))
    }
    if (ry[1L] >= 1582 || all(yi >= 1582L)) {
      return(as.numeric(lubridate::make_date(yi, as.integer(m), as.integer(d))) + 3653)
    }
  }
  miss <- is.na(y) | is.na(m) | is.na(d)
  yf <- floor(y)
  mf <- floor(m)
  df <- floor(d)
  yf <- yf + (yf >= 0 & yf < 100) * (1900 + 100 * (yf < 40))
  ok <- !miss & yf >= 1582 & yf < 4000 & mf >= 1 & mf <= 12 & df >= 1 & df <= 31
  out <- rep(NA_real_, n)
  i <- which(ok)
  if (length(i)) {
    out[i] <- as.numeric(lubridate::make_date(
      as.integer(yf[i]),
      as.integer(mf[i]),
      as.integer(df[i])
    )) +
      3653
  }
  bad <- which(!ok & !miss)
  if (length(bad)) {
    out[bad] <- mdy_general(m[bad], d[bad], y[bad])
  }
  out
}

mdy_general <- function(m, d, y) {
  # arguments are truncated to integers; years 0-99 use the YEARCUTOFF window
  # (1940-2039); valid years 1582-20000 (invalid arguments: fn_policy)
  y <- floor(y)
  i2 <- which(!is.na(y) & y >= 0 & y < 100)
  if (length(i2)) {
    yi <- y[i2]
    y[i2] <- ifelse(yi < 40, 2000 + yi, 1900 + yi)
  }
  out <- from_ymd(y, floor(m), floor(d))
  bad_y <- !is.na(y) & (y < 1582 | y > 20000)
  if (any(bad_y)) {
    out[bad_y] <- NA_real_
  }
  out
}
#' @export
sas_f_year <- function(x) date_part(x, "year")
#' @export
sas_f_month <- function(x) date_part(x, "month")
#' @export
sas_f_day <- function(x) date_part(x, "day")
#' @export
sas_f_weekday <- function(x) date_part(x, "wday")
#' @export
sas_f_qtr <- function(x) floor((date_part(x, "month") - 1) / 3) + 1
#' @export
sas_f_today <- function() as.numeric(Sys.Date() - sas_epoch)
#' @export
sas_f_date <- function() sas_f_today()
#' @export
sas_f_datepart <- function(x) floor(x / 86400) + 0 # DATEPART(-0) is 0
#' @export
sas_f_timepart <- function(x) x - floor(x / 86400) * 86400
#' @export
sas_f_hour <- function(x) floor((x %% 86400) / 3600)
#' @export
sas_f_minute <- function(x) ifelse(!is.na(x) & x == 0, x, floor((x %% 3600) / 60)) # MINUTE(-0) is -0
#' @export
sas_f_second <- function(x) ifelse(!is.na(x) & x == 0, x, x %% 60) # SECOND(-0) is -0
#' @export
sas_f_hms <- function(h, m, s) h * 3600 + m * 60 + s

# LAG ---------------------------------------------------------------------

#' LAG queue for row-wise (L3) code; one queue per call site
#' @export
#' @keywords internal
sas_rt_lag <- function(state, key, value, n = 1L, length = NULL) {
  q <- state[[key]]
  if (is.null(q)) {
    # character values: blanks of the length of the argument (`length`)
    q <- rep(list(if (is.character(value)) strrep(" ", length %||% 0L) else NA_real_), n)
  }
  state[[key]] <- c(q[-1L], list(value))
  q[[1L]]
}

# Formats -----------------------------------------------------------------

strip_zeros <- function(s) ifelse(grepl(".", s, fixed = TRUE), sub("\\.?0+$", "", s), s)

# 15 digits of v (a leading "0" counts as a digit): the first 15 digits of
# the display value fl(|v| * (1 + 2^-52)), truncated (just below the next
# 15-digit decimal, the digits round up exactly when the display value reaches
# it).
best_digits15 <- function(v, w) {
  if (!length(v)) {
    return(numeric())
  }
  a <- abs(v)
  intd <- ifelse(a < 1, 1L, nchar(sprintf("%.0f", floor(a))))
  dd <- pmax(15L - intd, 0L)
  s <- sprintf("%.*f", dd + 25L, display_value(a))
  dot <- regexpr(".", s, fixed = TRUE)
  keep <- paste0(substr(s, 1L, dot - 1L), substr(s, dot + 1L, dot + dd))
  nk <- nchar(keep)
  r <- as.numeric(paste0(substr(keep, 1L, nk - dd), ".", substring(keep, nk - dd + 1L)))
  ifelse(v < 0, -r, r)
}

# Significant digits shown by a BESTw. text (leading and trailing zeros and
# the exponent not counted)
best_sig <- function(s) {
  d <- gsub("[^0-9]", "", sub("E.*$", "", s))
  nchar(sub("0+$", "", sub("^0+", "", d)))
}

#' BESTw. format (right-aligned to width w)
#' @param x Numeric vector.
#' @param w Width.
#' @keywords internal
sas_fmt_best <- function(x, w = 12L) {
  w <- vctrs::vec_cast(w %||% 12L, integer())
  # one whole number whose digits fit (row-wise code): the steps below for it
  # (best_values() writes its digits, 0 for zero)
  if (
    is.double(x) && length(x) == 1L && length(w) == 1L && !is.na(w) && is.finite(x) && x == trunc(x)
  ) {
    s <- if (x == 0) "0" else sprintf("%.0f", x)
    k <- w - nchar(s)
    if (k >= 0L) {
      return(paste0(strrep(" ", k), s))
    }
  }
  code <- sas_miss_code(x)
  out <- character(length(x))
  err <- rep(NA_character_, length(x))
  miss <- which(!is.na(code))
  out[miss] <- miss_text(code[miss])
  # -0 is written as 0, and so is a number below the smallest normal number
  # (only an informat such as HEX16. stores one)
  zero <- which(is.na(code) & (x == 0 | abs(x) < sas_double_min))
  out[zero] <- "0"
  i <- which(is.na(code) & abs(x) >= sas_double_min)
  if (length(i)) {
    r <- best_values(x[i], w)
    out[i] <- r$text
    err[i] <- r$err
  }
  # the first value (in order) whose text is not supported fails loud
  raise_first(err)
  # right-aligned in w columns (the texts are ASCII)
  pad <- w - nchar(out)
  pad[pad < 0L] <- 0L
  paste0(strrep(" ", pad), out)
}

# BESTw. text of non-missing, non-zero values, all at once: list(text, err).
# Each step works on the values without an error so far; err keeps the first
# message of each value.
best_values <- function(v, w) {
  n <- length(v)
  neg <- v < 0
  err <- rep(NA_character_, n)
  put_err <- function(i, msg) {
    k <- is.na(err[i])
    err[i[k]] <<- msg[k]
  }
  a <- abs(v)
  nb <- which((w <= 5L & a < 1) | (w <= 7L & a < 1e-3))
  if (length(nb)) {
    put_err(
      nb,
      paste0(
        "BEST",
        w,
        ". for a value below 1 in magnitude (",
        fmt17(v[nb]),
        "): the narrow-width rules are not supported"
      )
    )
  }
  inf <- which(is.infinite(v))
  if (length(inf)) {
    put_err(inf, rep(paste0("BEST", w, ". of an infinite value: not supported"), length(inf)))
  }
  live <- function() is.na(err)
  # above 16 columns at most 15 digits are written (a leading 0 counts),
  # truncating unless the value lies within the display fuzz below the next
  # digit
  if (w > 16L) {
    b <- which(live() & v != trunc(v) & a >= 1e-5)
    v[b] <- best_digits15(v[b], w)
    a <- abs(v)
  }
  s <- rep(NA_character_, n)
  wh <- which(live() & v == trunc(v) & a < 10^w)
  s[wh] <- sprintf("%.0f", v[wh])
  s[wh[nchar(s[wh]) > w]] <- NA_character_
  # fixed notation: the largest number of decimals d (at most 15 significant
  # digits) whose text fits in w columns, one d at a time over all values;
  # above 15 columns a value below 1E-5 is written in E notation (below)
  f <- which(live() & is.na(s) & !(w > 15L & a < 1e-5))
  if (length(f)) {
    vf <- v[f]
    af <- a[f]
    ub <- 14L - as.integer(floor(log10(af)))
    ub[ub < 0L] <- 0L
    ub[ub > w - 1L] <- w - 1L
    # widths that cannot fit before rounding are skipped (rounding adds at
    # most one digit): a value takes part from its largest d that may fit
    intlen <- nchar(sprintf("%.0f", trunc(af))) + neg[f]
    top <- w - intlen - 1L
    k <- top > ub
    top[k] <- ub[k]
    fopen <- rep(TRUE, length(f))
    for (d in seq(max(top, 0L), 0L)) {
      j <- which(fopen & (if (d > 0L) d <= top else intlen <= w))
      if (!length(j)) {
        next
      }
      if (w > 16L) {
        # above 16 columns v already holds the 15 digits (best_digits15):
        # written as they are; dropping some of them is not supported
        r <- display_fixed_v(vf[j], d, exact = TRUE)
        ne <- which(is.na(r$err))
        drop <- ne[as.numeric(r$text[ne]) != vf[j[ne]]]
        if (length(drop)) {
          r$err[drop] <- paste0(
            "BEST",
            w,
            ". of ",
            fmt17(vf[j[drop]]),
            ": fewer than its 15 digits in fixed ",
            "notation is not supported"
          )
        }
      } else {
        # the one display engine (half away from zero on the display value)
        r <- display_fixed_v(vf[j], d)
      }
      e <- !is.na(r$err)
      put_err(f[j[e]], r$err[e])
      fopen[j[e]] <- FALSE
      cand <- strip_zeros(r$text)
      fit <- !e & nchar(cand) <= w
      keep <- fit & !(cand %in% c("0", "-0"))
      s[f[j[keep]]] <- cand[keep]
      fopen[j[fit]] <- FALSE
    }
  }
  sci <- rep(NA_character_, n)
  tiny <- a < 1e-5
  if (w <= 15L) {
    # too large for fixed notation: the E form of w.d (integer mantissa
    # allowed); else (values below 1 or below 1E-5) the E form of w.d too
    g <- which(live() & (is.na(s) | tiny))
    if (length(g)) {
      r <- sci_fit_v(v[g], w)
      put_err(g, r$err)
      sci[g] <- r$text
      big <- g[a[g] >= 1 & is.na(s[g])]
      # w.d writes an integer mantissa ("25E5"); for BEST6. of 2500000 the
      # choice between that and "2.5E6" is not supported
      im <- big[!is.na(sci[big]) & grepl("^-?[0-9]{2,}E", sci[big])]
      put_err(
        im,
        paste0(
          "BEST",
          w,
          ". of ",
          fmt17(v[im]),
          " in E notation with an integer mantissa (",
          sci[im],
          "): not supported"
        )
      )
      below1 <- setdiff(g, big)
      below1 <- below1[live()[below1] & !is.na(sci[below1]) & a[below1] < 1]
      if (length(below1)) {
        sci[below1] <- best_below1(v[below1], w, sci[below1], put_err, below1)
      }
    }
  } else {
    g <- which(live() & (is.na(s) | tiny))
    if (length(g)) {
      sci[g] <- best_wide_e(v[g], w, put_err, g)
    }
  }
  # tiny values: E notation when it shows at least as many significant digits
  # (BEST12. of 1E-6 is 1E-6; below 1E-5 the E form wins a tie at every
  # width; at widths above 15 a value below 1E-5 is written in E notation)
  ch <- which(live() & !is.na(sci))
  if (length(ch)) {
    ss <- s[ch]
    sg_sci <- best_sig(sci[ch])
    sg_s <- best_sig(ifelse(is.na(ss), "", ss))
    use <- is.na(ss) | sg_sci > sg_s | (tiny[ch] & sg_sci >= sg_s) | (w > 15L & tiny[ch])
    s[ch[use]] <- sci[ch[use]]
  }
  text <- s
  text[is.na(s)] <- strrep("*", w)
  text[!live()] <- NA_character_
  list(text = text, err = err)
}

# Below 1 (BESTw., w <= 15): when the decimal mantissa has room for fewer
# than three digits (trailing zeros counted), an integer mantissa with a
# negative exponent that shows more digits, or as many in fewer columns, is
# written instead (-102E-14, -16E-13); the rule holds for BEST8.-BEST12. and
# is applied at every width that reaches here.  `idx` are the positions of v
# for put_err().
best_below1 <- function(v, w, sci, put_err, idx) {
  n <- length(v)
  ok <- rep(TRUE, n)
  neg <- v < 0
  pre <- sci_digits_v(v)
  fail <- function(j, e) {
    if (!length(j)) {
      return()
    }
    b <- which(!is.na(e))
    put_err(idx[j[b]], e[b])
    ok[j[b]] <<- FALSE
  }
  # the largest k (mantissa decimals) whose E form fits
  kfit <- rep(-1L, n)
  open <- rep(TRUE, n)
  for (k in seq(min(w - 2L, 12L), 0L)) {
    j <- which(open & ok)
    if (!length(j)) {
      break
    }
    e <- sci_dec_v(v[j], k, pre = sci_digits_sub(pre, j))
    fail(j, e$err)
    fits <- is.na(e$err) & neg[j] + (k + 1L) + (k > 0L) + 1L + nchar(as.character(e$ex)) <= w
    kfit[j[fits]] <- k
    open[j[fits]] <- FALSE
  }
  alt <- rep(NA_character_, n)
  sg <- best_sig(sci)
  for (nd in 2:min(13L, w)) {
    j <- which(ok & kfit >= 0L & kfit + 1L < 3L)
    if (!length(j)) {
      break
    }
    e <- sci_dec_v(v[j], nd - 1L, pre = sci_digits_sub(pre, j))
    fail(j, e$err)
    digits <- gsub(".", "", e$mant, fixed = TRUE)
    d2 <- sub("0+$", "", digits)
    t <- paste0(ifelse(neg[j], "-", ""), d2, "E", e$ex - (nchar(d2) - 1L))
    better <- is.na(e$err) &
      nchar(t) <= w &
      nchar(d2) >= sg[j] &
      (nchar(d2) > sg[j] | nchar(t) < nchar(sci[j]))
    aj <- alt[j]
    st <- best_sig(t)
    sa <- best_sig(ifelse(is.na(aj), "", aj))
    take <- better & (is.na(aj) | st > sa | (st == sa & nchar(t) < nchar(aj)))
    alt[j[take]] <- t[take]
  }
  ifelse(is.na(alt), sci, alt)
}

# Wide widths (w > 15): as many mantissa decimals k as fit in w (at most 14
# significant digits): k >= 13 the 14-digit rule (e14_digits, k passed on),
# k <= 12 sci_dec_text; a text that still does not fit fails loud.  `idx`
# are the positions of v for put_err().
best_wide_e <- function(v, w, put_err, idx) {
  n <- length(v)
  a <- abs(v)
  neg <- v < 0
  sgn <- ifelse(neg, "-", "")
  out <- rep(NA_character_, n)
  ok <- rep(TRUE, n)
  fail <- function(j, e) {
    if (!length(j)) {
      return()
    }
    b <- which(!is.na(e))
    put_err(idx[j[b]], e[b])
    ok[j[b]] <<- FALSE
  }
  ex0 <- as.integer(sub("^.*e", "", sprintf("%.13e", a)))
  k <- w - neg - 3L - (ex0 < 0) - nchar(as.character(abs(ex0)))
  # BEST16.-BEST19. and k = 13: the choice of k and the 14th-digit carry
  # are not supported (fail loud), except for mantissas of at most 4
  # significant digits (BEST16. of -1E15, 1E20, 1.234E-7, 1E-10), where
  # every k >= 3 and every carry rule give the same text
  nsig <- nchar(sub("0+$", "", gsub("[^0-9]", "", sub("e.*$", "", sprintf("%.14e", a)))))
  j <- which((w <= 19L | k == 13L) & nsig > 4L)
  fail(
    j,
    paste0(
      "BEST",
      w,
      ". of ",
      fmt17(v[j]),
      " in E notation",
      if (w <= 19L) " at widths 16-19" else " with 13 mantissa decimals",
      ": not supported"
    )
  )
  j <- which(ok & k >= 13L)
  if (length(j)) {
    g <- e14_digits_v(v[j], k[j])
    fail(j, g$err)
    m <- sub("0+$", "", g$keep)
    m <- ifelse(nchar(m) > 1L, paste0(substr(m, 1L, 1L), ".", substring(m, 2L)), m)
    out[j] <- paste0(sgn[j], m, "E", ifelse(g$ex < 0, "-", ""), abs(g$ex))
  }
  for (kk in sort(unique(k[ok & k < 13L]))) {
    j <- which(ok & k == kk)
    e <- sci_dec_v(v[j], kk)
    fail(j, e$err)
    out[j] <- e$text
  }
  j <- which(ok & nchar(out) > w)
  fail(
    j,
    paste0(
      "BEST",
      w,
      ". of ",
      fmt17(v[j]),
      ": the E form ",
      out[j],
      " does not fit (not supported)"
    )
  )
  out
}

# PUT ---------------------------------------------------------------------

#' Text written by PUT for one value (list or named output)
#' @export
#' @keywords internal
sas_rt_put_value <- function(value, fmt = NULL) {
  # list and named output write character values without leading blanks
  if (is.character(value)) {
    return(strip_both(sas_format(value, fmt)))
  }
  trimws(sas_format(value, fmt))
}
#' @export
sas_rt_put_named <- function(name, value, fmt = NULL) {
  if (length(value) == 0) {
    return(character())
  }
  out <- sas_rt_put_value(value, fmt)
  # a blank character value is written as one blank ("r=  next=...")
  if (is.character(value)) {
    out[!nzchar(out)] <- " "
  }
  paste0(name, "=", out)
}

#' Assemble one PUT line per row
#' @export
#' @keywords internal
sas_rt_put_line <- function(..., .lit = NULL, .ls = rt_linesize(), .file = FALSE, .line = NULL) {
  parts <- list(...)
  if (length(parts) == 0) {
    return("")
  }
  if (any(lengths(parts) == 0)) {
    return(character())
  }
  # List output writes a blank after each value; literals add none.
  lit <- .lit %||% rep(FALSE, length(parts))
  parts <- Map(function(p, l) if (l) p else paste0(p, " "), parts, lit)
  line <- rlang::exec(paste0, !!!unname(parts))
  if (any(nchar(line) > .ls)) {
    # the log line size is 132 (a FILE: its LRECL): an item that does not fit starts a new line
    line <- vapply(
      seq_along(line),
      function(i) {
        cur <- ""
        out <- character()
        for (p in parts) {
          t <- rep_len(p, length(line))[i]
          if (nchar(cur) > 0 && nchar(cur) + nchar(chr_rtrim(t)) > .ls) {
            out <- c(out, chr_rtrim(cur))
            cur <- ""
          }
          cur <- paste0(cur, t)
        }
        paste(c(out, chr_rtrim(cur)), collapse = "\n")
      },
      ""
    )
    # a FILE record still longer than LRECL (one item wider than the record) is
    # split across records by SAS; that is not implemented yet
    if (.file && any(nchar(chr_rtrim(unlist(strsplit(line, "\n", fixed = TRUE)))) > .ls)) {
      abort_unsupported_construct("PUT item longer than the FILE LRECL", .line)
    }
    # the log: a PUT of one item wider than LINESIZE is cut every LINESIZE
    # characters (for one item; after other items it is not)
    if (!.file && length(parts) == 1L) {
      line <- vapply(
        line,
        function(l) {
          l <- chr_rtrim(l)
          if (nchar(l) <= .ls) {
            return(l)
          }
          paste(
            substring(
              l,
              seq(1L, nchar(l), by = .ls),
              pmin(seq(1L, nchar(l), by = .ls) + .ls - 1L, nchar(l))
            ),
            collapse = "\n"
          )
        },
        "",
        USE.NAMES = FALSE
      )
    }
  }
  chr_rtrim(line)
}

#' PUT lines kept where the statement stands (L2)
#'
#' A PUT statement before other statements of a vectorised step: the
#' pipeline computes its line in column `col` and `sas_rt_put_keep()` keeps
#' the lines of the rows where it runs (`guard`), with their row number `.r`,
#' then drops the column. `sas_rt_put_flush()` returns every kept line in row
#' order, the lines of one row in statement order.
#' @param df The data of the step at the PUT statement.
#' @param puts The result of `sas_rt_put_new()`.
#' @param col The name of the line column.
#' @param guard NULL or the name of the logical guard column.
#' @export
#' @keywords internal
sas_rt_put_new <- function() {
  puts <- new.env(parent = emptyenv())
  puts$r <- list()
  puts$text <- list()
  puts
}

#' @rdname sas_rt_put_new
#' @export
sas_rt_put_keep <- function(df, puts, col, guard = NULL) {
  n <- nrow(df)
  text <- df[[col]]
  if (length(text) != n) {
    text <- rep_len(text, n)
  }
  r <- df$.r
  if (!is.null(guard)) {
    on <- which(sas_true(df[[guard]]))
    text <- text[on]
    r <- r[on]
  }
  env_append(puts, "r", r)
  env_append(puts, "text", as.character(text))
  df[[col]] <- NULL
  df
}

#' @rdname sas_rt_put_new
#' @export
sas_rt_put_flush <- function(puts) {
  r <- vctrs::list_unchop(puts$r, ptype = integer())
  text <- vctrs::list_unchop(puts$text, ptype = character())
  # stable: the parts were kept in statement order
  out <- text[order(r, method = "radix")]
  # NA: a PUT with pointer controls that writes no line (sas_rt_put_layout())
  out[!is.na(out)]
}

#' Interleave several guarded PUT statements row by row (L1/L2)
#' @export
#' @keywords internal
sas_rt_put_rows <- function(lines, guards, n = NULL) {
  n <- n %||% max(lengths(lines), lengths(guards), 0L)
  if (n == 0) {
    return(character())
  }
  # a line is computed once (literals only) or per row
  if (!all(lengths(lines) %in% c(1L, n)) || !all(lengths(guards) %in% c(1L, n))) {
    rlang::abort(
      "sas_rt_put_rows(): a PUT line or guard does not have one value per row.",
      .internal = TRUE
    )
  }
  lines <- lapply(lines, rep_len, n)
  guards <- lapply(guards, function(g) rep_len(sas_true(g), n))
  txt <- vctrs::vec_interleave(!!!unname(lines), .ptype = character())
  keep <- vctrs::vec_interleave(!!!unname(guards), .ptype = logical())
  out <- as.vector(txt)[as.vector(keep)]
  # NA: a PUT with pointer controls that writes no line (sas_rt_put_layout())
  out[!is.na(out)]
}

# Data sets ---------------------------------------------------------------

sort_keys <- function(df, by) {
  keys <- list()
  for (v in by) {
    x <- df[[v]]
    if (is.character(x)) {
      keys <- c(keys, list(chr_order_key(x)))
    } else {
      code <- sas_miss_code(x)
      keys <- c(keys, list(ifelse(is.na(code), 99L, code), ifelse(is.na(x), 0, x)))
    }
  }
  keys
}

sas_order <- function(df, by, descending = rep(FALSE, length(by))) {
  if (nrow(df) == 0) {
    return(integer())
  }
  keys <- sort_keys(df, by)
  dec <- vctrs::list_unchop(
    lapply(seq_along(by), function(k) {
      rep(descending[k], if (is.character(df[[by[k]]])) 1L else 2L)
    }),
    ptype = logical(),
    name_spec = rlang::zap()
  )
  rlang::exec(order, !!!unname(keys), decreasing = dec, method = "radix")
}

#' Stop with a SAS-style error when a data set is not sorted by the BY variables
#' @export
#' @keywords internal
sas_rt_check_sorted <- function(df, by, descending = rep(FALSE, length(by))) {
  missing_vars <- setdiff(by, names(df))
  if (length(missing_vars) > 0) {
    abort_runtime(paste0("BY variable ", missing_vars[1], " not found"))
  }
  if (nrow(df) > 1) {
    res <- integer(nrow(df) - 1L)
    for (k in seq_along(by)) {
      x <- df[[by[k]]]
      ck <- sas_cmp(x[-nrow(df)], x[-1L])
      if (descending[k]) {
        ck <- -ck
      }
      res <- ifelse(res == 0L, ck, res)
    }
    if (any(res > 0L)) abort_runtime(paste("data set is not sorted by", paste(by, collapse = " ")))
  }
  df
}

same_value <- function(a, b) {
  if (is.character(a)) {
    return(chr_rtrim(a) == chr_rtrim(b))
  }
  sas_cmp(a, b) == 0L
}

key_change <- function(...) {
  keys <- list(...)
  n <- length(keys[[1]])
  chg <- rep(FALSE, n)
  if (n == 0) {
    return(chg)
  }
  chg[1] <- TRUE
  if (n > 1) {
    for (v in keys) {
      # a character key is trimmed once (not once for each shifted copy)
      if (is.character(v)) {
        v <- chr_rtrim(v)
        chg[-1] <- chg[-1] | v[-1] != v[-n]
      } else {
        chg[-1] <- chg[-1] | !same_value(v[-1], v[-n])
      }
    }
  }
  chg
}

#' Collect PDV rows written by OUTPUT into a tibble
#' @export
#' @keywords internal
sas_rt_rows_to_tibble <- function(rows, proto) {
  cols <- lapply(names(proto), function(v) {
    vapply(rows, function(r) r[[v]], FUN.VALUE = proto[[v]], USE.NAMES = FALSE)
  })
  names(cols) <- names(proto)
  tibble::as_tibble(cols)
}

# Control flow signals for L3 code ----------------------------------------

#' @export
sas_rt_select_error <- function(line) {
  abort_runtime("no WHEN clause matched and there is no OTHERWISE", line)
}

#' DO loop test for an iterative DO
#'
#' The index passes the stop value only when it is past it by more than a
#' small fraction of |BY|: an index that a fractional BY carried just beyond
#' the stop value by rounding (`do f = 0 to 0.3 by 0.1;`: 0.30000000000000004)
#' still runs the body.  The fraction lies between 1.05e-8 and 1.055e-8; an
#' index inside that band fails loud.
#' @export
#' @keywords internal
sas_rt_do_test <- function(i, to, by) {
  if (is.na(by) || by == 0) {
    abort_runtime("invalid DO loop BY value")
  }
  if (is.na(i) || is.na(to)) {
    abort_runtime("invalid DO loop control value")
  }
  if (if (by > 0) i <= to else i >= to) {
    return(TRUE)
  }
  do_within_fuzz(i, to, by)
}

# The bound test of an iterative DO for an index `i` past the stop value
# `to`: TRUE (the body runs) when it is past by at most 1.0500003e-8 * |BY|, FALSE
# from 1.0549987e-8 * |BY| on; in between it fails loud.
do_fuzz_lo <- 1.0500003e-8
do_fuzz_hi <- 1.0549987e-8
do_within_fuzz <- function(i, to, by) {
  d <- (i - to) / by
  if (d <= do_fuzz_lo) {
    return(TRUE)
  }
  if (d >= do_fuzz_hi) {
    return(FALSE)
  }
  abort_unsupported(
    "an iterative DO whose index passes the stop value by between 1.0500003e-8 and 1.0549987e-8 times BY"
  )
}

#' Running total for a vectorised sum statement (`n + x;`)
#'
#' The accumulator after each row: the additions in row order in double
#' precision (as SUM(acc, x): a missing value counts as +0, both missing stay
#' missing); never cumsum(), which accumulates in extended precision.  With
#' `first` (the FIRST. flag of a reset `if first.g then n = init;`) the total
#' starts again at `init` on every row where the flag is set.  The additions
#' are those of [collapse::fcumsum()] over [sas_rt_sum_incr()].  An addition
#' that overflows (a data error in a SAS program) fails loud.
#' @export
#' @keywords internal
sas_rt_cumsum <- function(x, init, n, first = NULL) {
  inc <- sas_rt_sum_incr(x, init, first, n)
  g <- if (!is.null(first)) sas_rt_runs(first)
  sas_rt_sum_total(collapse::fcumsum(inc, g = g, na.rm = TRUE))
}

#' Increments of a sum statement for collapse::fcumsum()
#'
#' `collapse::fcumsum(sas_rt_sum_incr(x, start, first), g = sas_rt_runs(first))`
#' is the running total of the sum statement `v + x;` whose accumulator is
#' `start` on the first row and on every row where `first` is set: the
#' (grouped) cumulative sum adds the increments in row order in double
#' precision, one addition per row, as the sum statement does.  A missing `x`
#' adds 0; the first row of each run carries `start + x` (the first addition
#' of the sum statement).  A missing `start` (`.`, reset with `v = .`) stays
#' missing while the values of the run are missing: those rows keep their
#' missing value (fcumsum with `na.rm = TRUE` leaves them and skips them), the
#' first value that is not missing starts the total at `0 + x`.  `start` must
#' not be -0 (fcumsum begins at +0).
#' @param x The values added (numeric, as long as the data).
#' @param start The accumulator before the first addition of a run.
#' @param first NULL or the FIRST. flag that starts a new run.
#' @param n The number of rows (`x` is recycled to it).
#' @param run NULL (the statement runs on every row) or a logical vector: the
#'   rows where it runs (inside IF/SELECT); the other rows add nothing.
#' @param init The accumulator before the first row when `first` is not set
#'   there (a reset under conditions, `if c then v = 0;`): the RETAIN value
#'   (not missing, not -0).
#' @export
#' @keywords internal
sas_rt_sum_incr <- function(
  x,
  start,
  first = NULL,
  n = length(first %||% x),
  run = NULL,
  init = start
) {
  x <- rep_len(as.numeric(x), n)
  start <- as.numeric(start)
  if (n == 0L) {
    return(x)
  }
  if (has_subnormal(x) || has_subnormal(start)) {
    abort_subnormal("a sum statement")
  }
  # rows where the sum statement does not run (`run` not TRUE) add nothing
  skip <- if (is.null(run)) rep(FALSE, n) else !(rep_len(as.logical(run), n) %in% TRUE)
  if (is.na(start)) {
    # per run: the leading missing values keep the missing total (their kind
    # must be the total's), the first value that is not missing starts it;
    # a row where the statement does not run keeps the total as it is
    miss <- is.na(x) | skip
    g <- if (!is.null(first)) sas_rt_runs(first)
    seen <- collapse::fcumsum(as.integer(!miss), g = g) > 0L
    lead <- which(!seen & !skip)
    if (length(lead) && any(sas_miss_code(x[lead]) != sas_miss_code(start))) {
      abort_unsupported("a sum statement adding a missing value of another kind to a missing total")
    }
    x[!seen & skip] <- start
    prev <- c(FALSE, seen[-n])
    if (!is.null(first)) {
      prev[as.logical(first)] <- FALSE
    }
    x[seen & miss] <- 0
    on <- which(seen & !prev)
    x[on] <- 0 + x[on]
    return(x)
  }
  if (start == 0 && 1 / start < 0) {
    abort_unsupported("a sum statement whose total starts at -0")
  }
  x[is.na(x) | skip] <- 0
  if (is.null(first)) {
    x[1L] <- start + x[1L]
    return(x)
  }
  first <- rep_len(as.logical(first), n)
  init <- as.numeric(init)
  if (!first[1L]) {
    if (is.na(init) || (init == 0 && 1 / init < 0)) {
      abort_unsupported("a sum statement whose total starts at a missing value or -0")
    }
    x[1L] <- init + x[1L]
  }
  starts <- which(first)
  x[starts] <- start + x[starts]
  x
}

#' A temporary array of constants as a look-up
#'
#' The values of the elements at subscripts `i` of a one-dimensional
#' _TEMPORARY_ array with initial values `vals` and lower bound `lo` that the
#' step never assigns. A subscript that is not a whole number is truncated
#' toward zero (as everywhere in sasonr arrays). A subscript outside the bounds
#' after truncation (also a missing one) is unsupported here: the engine
#' re-runs the step row by row, which raises the out-of-range error where it
#' occurs.
#' @param i The subscripts (numeric).
#' @param vals The initial values of the elements.
#' @param lo The lower bound of the array.
#' @export
#' @keywords internal
sas_rt_tarr <- function(i, vals, lo) {
  k <- trunc(as.numeric(i)) - lo + 1
  ok <- !is.na(k) & k >= 1 & k <= length(vals)
  if (!all(ok)) {
    abort_unsupported("an array subscript out of range in vectorised code")
  }
  vals[k]
}

#' Run numbers of a FIRST. flag (the groups of collapse::fcumsum())
#'
#' 1 on the first row, one more on every row where `first` is set, as a
#' collapse `qG` grouping vector.
#' @param first A FIRST. flag (numeric 0/1 or logical).
#' @export
#' @keywords internal
sas_rt_runs <- function(first) {
  f <- as.logical(first)
  if (length(f)) {
    f[1L] <- TRUE
  }
  id <- cumsum(f)
  structure(id, N.groups = if (length(id)) id[length(id)] else 0L, class = c("qG", "na.included"))
}

#' The running total of a vectorised sum statement, checked
#'
#' An addition that overflows (a data error in a SAS program: its NOTE,
#' `_ERROR_`, a missing result) is not supported and fails loud.
#' @param x The result of collapse::fcumsum() over [sas_rt_sum_incr()].
#' @export
#' @keywords internal
sas_rt_sum_total <- function(x) {
  if (any(is.infinite(x))) {
    abort_unsupported("a sum statement whose addition overflows")
  }
  # a running total below the smallest normal number: not known
  if (has_subnormal(x)) {
    abort_subnormal("a sum statement")
  }
  x
}

#' A retained running value over the rows: `t = t + e;`
#'
#' Row by row `t[r] = t[r - 1] + e[r]` with the + operator of the step
#' (missing when an operand is missing, its place counted for the NOTE),
#' starting from `start` on the first row, or on every row of the FIRST. flag
#' `first` (the reset `if first.g then t = c;`). The additions run in row order
#' in double precision (collapse::fcumsum()); the result is checked against
#' the operator applied to the previous values, and anything else (a total
#' that overflows, a difference in the last bit) is not supported here (the
#' step then runs row by row).
#' @param e The values added (numeric, one per row).
#' @param start The value before the first row (of each run of `first`).
#' @param first NULL or the FIRST. flag of the reset.
#' @param n The number of rows (`e` is recycled to it).
#' @param side `"lhs"` for `t + e`, `"rhs"` for `e + t`.
#' @param .at,.exact,.gen_a,.gen_b As for the + operator ([sas_rt_arith()]).
#' @export
#' @keywords internal
sas_rt_recur_add <- function(
  e,
  start,
  first = NULL,
  n = length(first %||% e),
  side = "lhs",
  .at = NULL,
  .exact = TRUE,
  .gen_a = FALSE,
  .gen_b = FALSE
) {
  if (!is.double(e) && !is.logical(e) && !is.integer(e) || is.object(e)) {
    abort_unsupported("a running value of a value that is not a plain number")
  }
  e <- rep_len(as.numeric(e), n)
  start <- as.numeric(start)
  if (n == 0L) {
    return(e)
  }
  if (is.null(first)) {
    starts <- 1L
    g <- NULL
  } else {
    f <- as.logical(first)
    if (!isTRUE(f[1L])) {
      abort_unsupported("a running value whose first row is not a FIRST. row")
    }
    starts <- which(f)
    g <- sas_rt_runs(first)
  }
  x <- e
  x[starts] <- start + e[starts]
  miss <- is.na(x)
  any_miss <- any(miss)
  if (any_miss) {
    # missing from the first missing value of a run on
    after <- collapse::fcumsum(as.integer(miss), g = g) > 0L
    x[miss] <- 0
  }
  tot <- collapse::fcumsum(x, g = g)
  attributes(tot) <- NULL
  if (any_miss) {
    tot[after] <- NA_real_
  }
  if (any(is.infinite(tot))) {
    abort_unsupported("a running value whose addition overflows")
  }
  prev <- c(start, tot[-n])
  prev[starts] <- start
  raw <- if (side == "lhs") prev + e else e + prev
  raw[is.na(raw)] <- NA_real_
  if (!identical(raw, tot, num.eq = FALSE)) {
    abort_unsupported("a running value that differs from the addition row by row")
  }
  if (side == "lhs") {
    op_arith(prev, e, "+", .at = .at, .exact = .exact, .gen_a = .gen_a, .gen_b = .gen_b)
  } else {
    op_arith(e, prev, "+", .at = .at, .exact = .exact, .gen_a = .gen_a, .gen_b = .gen_b)
  }
}

#' The rows written by the OUTPUT statements of a vectorised step
#'
#' `sas_rt_snap_new(vars)` holds them; `df |> sas_rt_snap(snap, guard, to)`
#' (one per OUTPUT statement, where it stands in the pipeline) keeps the
#' output columns `vars` and the row number `.r` of the rows where the guard
#' column is TRUE (all rows without one) and returns `df` unchanged;
#' `sas_rt_snap_rows(snap, k)` gives the rows written to the `k`-th output
#' data set in the order the step writes them: by row, and within a row in
#' statement order.
#' @param vars The output columns (of all output data sets).
#' @export
#' @keywords internal
sas_rt_snap_new <- function(vars = character()) {
  snap <- new.env(parent = emptyenv())
  snap$vars <- c(vars, ".r")
  snap$parts <- list()
  snap$to <- list()
  snap
}

#' @rdname sas_rt_snap_new
#' @param df The data of the step at the OUTPUT statement.
#' @param snap The result of `sas_rt_snap_new()`.
#' @param guard NULL or the name of the logical guard column.
#' @param to NULL (an OUTPUT statement without data set names: every output
#'   data set) or the positions of the output data sets it names.
#' @export
sas_rt_snap <- function(df, snap, guard = NULL, to = NULL) {
  rows <- df[snap$vars]
  if (!is.null(guard)) {
    rows <- vctrs::vec_slice(rows, which(df[[guard]] %in% TRUE))
  }
  env_append(snap, "parts", rows)
  env_append(snap, "to", to)
  df
}

#' @rdname sas_rt_snap_new
#' @param k The position of the output data set on the DATA statement.
#' @export
sas_rt_snap_rows <- function(snap, k = 1L) {
  parts <- snap$parts
  if (length(snap$to)) {
    parts <- parts[vapply(snap$to, function(t) is.null(t) || k %in% t, NA)]
  }
  if (!length(parts)) {
    parts <- list(vctrs::vec_slice(snap$parts[[1]], 0L))
  }
  out <- vctrs::vec_rbind(!!!parts)
  out <- vctrs::vec_slice(out, order(out$.r, method = "radix"))
  out$.r <- NULL
  out
}

#' Forward fill for a retained variable (vectorised carry-forward)
#'
#' Row r takes the value of the last assignment k whose flag `sets[[k]]` is
#' true on that row, otherwise the result of row r - 1 (or `init`).
#' @export
#' @keywords internal
sas_rt_carry <- function(values, sets, init) {
  n <- length(sets[[1]])
  src <- integer(n)
  for (k in seq_along(sets)) {
    src[sets[[k]] %in% TRUE] <- k
  }
  cur <- rep(init, length.out = n)
  for (k in seq_along(values)) {
    on <- src == k
    cur[on] <- rep_len(values[[k]], n)[on]
  }
  pos <- cummax(ifelse(src > 0L, seq_len(n), 0L))
  out <- rep(init, length.out = n)
  out[pos > 0L] <- cur[pos[pos > 0L]]
  out
}

#' DIF for row-wise code
#' @export
#' @keywords internal
sas_rt_dif <- function(state, key, value, n = 1L, .at = NULL) {
  dif_value(value, sas_rt_lag(state, key, value, n), .at)
}

#' The element of a multi-dimensional array: subscripts `i` of dimensions
#' with lower bounds `lo` and sizes `dims` (row-major)
#' @export
#' @keywords internal
sas_rt_idx_md <- function(i, lo, dims) {
  k <- 0
  for (j in seq_along(dims)) {
    ij <- sas_rt_idx(i[j], lo[j], dims[j]) - 1L
    k <- k * dims[j] + ij
  }
  vctrs::vec_cast(k + 1, integer())
}

#' Validate an array subscript and convert it to a 1-based position
#'
#' A subscript that is not a whole number is truncated toward zero (sasonr
#' arrays do so); a missing one or one outside the bounds is an error.
#' @export
#' @keywords internal
sas_rt_idx <- function(i, lo, dim) {
  k <- trunc(i) - lo + 1
  if (length(k) != 1 || is.na(k) || k < 1 || k > dim) {
    abort_runtime("array subscript out of range")
  }
  # a plain double (the usual subscript): its integer
  if (is.double(k) && is.null(attributes(k))) {
    return(as.integer(k))
  }
  vctrs::vec_cast(k, integer())
}

#' Normalise an arithmetic result: special missing values and overflow
#' (infinite results) become the ordinary missing value; each overflow is a
#' data error ("A number has become too large").
#' @export
#' @keywords internal
sas_rt_num <- function(x, .at = NULL) {
  # one finite number that is 0 or normal (row-wise code): unchanged
  if (
    is.double(x) &&
      length(x) == 1L &&
      !is.object(x) &&
      is.finite(x) &&
      (x == 0 || abs(x) >= sas_double_min)
  ) {
    return(x)
  }
  inf <- is.infinite(x)
  if (any(inf)) {
    note_too_large(.at, sum(inf))
  }
  x[is.na(x) | inf] <- NA_real_
  # a number below the smallest normal number: the operators flush the
  # results that are known (op_arith(), op_div()) before they get here
  if (has_subnormal(x)) {
    abort_subnormal("an arithmetic result", .at)
  }
  x
}

# The smallest normal double (CONSTANT('SMALL')).
sas_double_min <- 2.2250738585072014e-308

# Numbers below the smallest normal number (subnormal numbers, 0 < |x| <
# 2^-1022).  Only an informat that reads the bits (HEX16.) produces one.
# Supported: the results of *, / and SUM that fall below it are a zero of
# their sign, HEX16. keeps the bits, BESTw. and w.d write 0, and such a number
# plus +0 is +0.  Everything else with a subnormal operand,
# argument or result fails loud, at these choke points: the operators
# (values.R), the comparisons (sas_cmp(), sas_true()), the function layer
# (fn_layer_check(), fn_layer_result(), sas_rt_fcall()), the sum statement
# (sas_rt_sum_incr(), sas_rt_sum_total()) and the PROC SQL summary functions.

# Whether `x` holds a subnormal number.
has_subnormal <- function(x) {
  if (!is.double(x) || !length(x)) {
    return(FALSE)
  }
  if (length(x) == 1L) {
    return(!is.na(x) && x != 0 && abs(x) < sas_double_min)
  }
  a <- abs(x)
  # (one pass in C: most vectors have no number below the smallest normal
  # one, zeros apart; only then is each value tested.  Base min(), not
  # collapse::fmin(): a step that needs nothing from collapse does not load
  # it; `Inf` keeps an all-missing vector quiet)
  mn <- min(a, Inf, na.rm = TRUE)
  if (is.na(mn) || mn >= sas_double_min) {
    return(FALSE)
  }
  any(a < sas_double_min & a > 0, na.rm = TRUE)
}

# Fail loud for a subnormal number in `what`.
abort_subnormal <- function(what, .at = NULL) {
  abort_unsupported(
    paste0(what, " of a number below the smallest normal number (not known)"),
    .at[1] %||% NULL
  )
}

# Numbers below the smallest normal number become a zero of their sign (the
# results of *, / and SUM).
flush_subnormal <- function(x) {
  if (!has_subnormal(x)) {
    return(x)
  }
  sub <- which(!is.na(x) & x != 0 & abs(x) < sas_double_min)
  x[sub] <- x[sub] * 0
  x
}

#' Formatted PUT output (`put x 8.2;`): the field keeps its alignment blanks
#' @export
#' @keywords internal
sas_rt_put_fvalue <- function(value, fmt) sas_format(value, fmt)

#' PUT with column/line pointer controls (`@n`, `+n`, `/`)
#'
#' Pieces are written into a line buffer at the current column (overwriting);
#' list and named output leave one blank after the value. `/` starts a new line.
#' `.ls`: the line size (the log's LINESIZE, a FILE's LRECL; `.file`); `.guard`:
#' the rows where the PUT executes (vectorised steps): the result then has one
#' element per row, NA where no line is written.
#' @export
#' @keywords internal
sas_rt_put_layout <- function(
  pieces,
  .ls = rt_linesize(),
  .line = NULL,
  .file = FALSE,
  .guard = NULL
) {
  n <- max(
    1L,
    unlist(lapply(pieces, function(p) {
      if (p$k == "text") {
        length(p$s)
      } else if (!is.null(p$v)) {
        length(p$v)
      } else {
        1L
      }
    })),
    length(.guard)
  )
  if (any(vapply(pieces, function(p) p$k == "text" && length(p$s) == 0, logical(1)))) {
    return(character())
  }
  run <- if (is.null(.guard)) rep(TRUE, n) else rep_len(sas_true(.guard), n)
  has_next <- any(vapply(pieces, function(p) p$k == "next", logical(1)))
  row <- function(i) {
    lines <- character()
    buf <- character()
    col <- 1L
    for (j in seq_along(pieces)) {
      p <- pieces[[j]]
      if (p$k == "next") {
        lines <- c(lines, chr_rtrim(paste(buf, collapse = "")))
        buf <- character()
        col <- 1L
        next
      }
      if (p$k %in% c("col", "rel")) {
        v <- rep_len(p$v, n)[i]
        if (is.na(v)) {
          abort_runtime("invalid PUT pointer value")
        }
        nc <- if (p$k == "col") trunc(v) else col + trunc(v)
        if (nc > 32767) {
          # a PUT to the log that starts with a pointer beyond 32767 writes no
          # line; other forms (a FILE, text before it, a `/`) are not implemented yet
          if (!.file && j == 1L && p$k == "col" && !has_next) {
            return(NA_character_)
          }
          abort_unsupported_construct("PUT pointer beyond the line size", .line)
        }
        # what a pointer beyond the line size writes is not implemented yet
        if (nc > .ls) {
          abort_unsupported_construct("PUT pointer beyond the line size", .line)
        }
        col <- max(1L, as.integer(nc))
        next
      }
      t <- rep_len(p$s, n)[i]
      ch <- strsplit(t, "")[[1]]
      if (length(buf) < col - 1L) {
        buf <- c(buf, rep(" ", col - 1L - length(buf)))
      }
      if (length(ch) > 0) {
        buf[col:(col + length(ch) - 1L)] <- ch
      }
      col <- col + length(ch)
      if (isTRUE(p$blank)) {
        if (length(buf) < col) {
          buf[col] <- " "
        }
        col <- col + 1L
      }
    }
    buf[is.na(buf)] <- " "
    out <- c(lines, chr_rtrim(paste(buf, collapse = "")))
    # a pointer line longer than the line size is not implemented yet (sas_rt_put_line() wraps list output)
    if (any(nchar(out) > .ls)) {
      abort_unsupported_construct("PUT with pointer controls writing past the line size", .line)
    }
    paste(out, collapse = "\n")
  }
  out <- rep(NA_character_, n)
  for (i in which(run)) {
    out[i] <- row(i)
  }
  if (is.null(.guard)) out[!is.na(out)] else out
}

# A scratch view of WORK `work` (an environment) for a step that may be run
# again: an empty environment whose parent is WORK, of class
# "sasonr_work_view".  Reads (`view[[nm]]`, `view$nm`) see the members the
# step wrote, else those of WORK; writes stay in the view; the members named
# in `empty` read with 0 observations.  WORK is neither changed nor copied:
# the caller commits the step's outputs (a copy of WORK for every step made a
# program's time grow as the square of its steps).  Code that lists the
# members uses work_view_names().
work_stage <- function(work, empty = character()) {
  out <- new.env(parent = work)
  for (nm in empty) {
    d <- get0(nm, envir = work, inherits = FALSE)
    if (!is.null(d)) {
      assign(nm, d[0, , drop = FALSE], envir = out)
    }
  }
  class(out) <- "sasonr_work_view"
  out
}

# The member names of WORK `work` or of a view of it (work_stage()).
work_view_names <- function(work) {
  if (inherits(work, "sasonr_work_view")) {
    return(union(ls(work, all.names = TRUE), ls(parent.env(work), all.names = TRUE)))
  }
  ls(work, all.names = TRUE)
}

#' @export
`[[.sasonr_work_view` <- function(x, i, ...) {
  get0(i, envir = x, inherits = TRUE)
}

#' @export
`$.sasonr_work_view` <- function(x, name) {
  get0(name, envir = x, inherits = TRUE)
}
