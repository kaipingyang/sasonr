# The once-per-distinct-value paths of the character helpers give what the
# per-value code gives, value for value (bytes, encodings, attributes).

old_rtrim <- function(x) sub(" +$", "", x)
old_cmp <- function(a, b) sasonr:::chr_cmp_vec(a, b)
old_bytes <- function(x) {
  wide <- grepl("[^\\x01-\\x7f]", x, perl = TRUE, useBytes = TRUE) & !is.na(x)
  if (!any(wide)) {
    return(nchar(x))
  }
  n <- nchar(x, type = "bytes")
  n[is.na(x)] <- NA_integer_
  n[wide] <- nchar(enc2utf8(x[wide]), type = "bytes")
  n
}
old_pad <- function(x, len) {
  x[is.na(x)] <- " "
  x <- substr(x, 1L, len)
  paste0(x, strrep(" ", pmax(0L, len - nchar(x))))
}

same_chr <- function(a, b) {
  expect_identical(a, b)
  expect_identical(Encoding(a), Encoding(b))
  expect_identical(lapply(a, charToRaw), lapply(b, charToRaw))
}

chr_samples <- function() {
  set.seed(42)
  base <- c("ABC", "ABC  ", "", " ", "  a b  ", "a\001", "a\001 ", "zz", NA)
  rep_x <- sample(base, 200, TRUE)
  uniq <- paste0("v", seq_len(100), c("", " ", "  ", "\002"))
  latin <- iconv("café  ", "UTF-8", "latin1")
  list(
    rep = rep_x,
    uniq = uniq,
    utf8 = c(rep_x, "été  "),
    latin1 = c(rep_x, latin),
    named = stats::setNames(rep_x, paste0("n", seq_along(rep_x))),
    short = base
  )
}

test_that("chr_rtrim() of many values equals the per-value trim", {
  for (x in chr_samples()) {
    same_chr(sasonr:::chr_rtrim(x), old_rtrim(x))
  }
})

test_that("chr_bytes() and chr_wide() of many values equal the per-value scans", {
  for (x in chr_samples()) {
    expect_identical(sasonr:::chr_bytes(x), old_bytes(x))
    expect_identical(
      sasonr:::chr_wide(x),
      grepl("[^\\x01-\\x7f]", x, perl = TRUE, useBytes = TRUE)
    )
  }
})

test_that("sas_as_char() of many values pads and cuts as value by value", {
  s <- chr_samples()
  for (x in s[c("rep", "uniq", "short")]) {
    for (len in c(0, 1, 3, 5, 12, 300)) {
      same_chr(sas_as_char(x, len), old_pad(x, len))
    }
  }
  # values already at their length come back as they are
  x <- sas_as_char(s$rep, 8)
  same_chr(sas_as_char(x, 8), x)
})

test_that("chr_cmp() of many values against one equals the value-by-value order", {
  for (x in chr_samples()) {
    for (b in c("ABC", "", "a", "a\001", "zz ", NA, "é")) {
      expect_identical(sasonr:::chr_cmp(x, b), old_cmp(x, b))
      expect_identical(sasonr:::chr_cmp(b, x), old_cmp(b, x))
    }
  }
})

test_that("chr_cmp() of two ASCII values compares the blank-padded bytes", {
  vals <- c("", " ", "a", "a ", "a\001", "a\001 ", "ab", "b", "A", "a\037", "~")
  for (a in vals) {
    for (b in vals) {
      expect_identical(sasonr:::chr_cmp(a, b), old_cmp(a, b), info = paste(a, b))
    }
  }
})

test_that("chr_bytes_set() has the maximum and the values of chr_bytes()", {
  for (x in chr_samples()) {
    a <- sasonr:::chr_bytes_set(x)
    b <- old_bytes(x)
    expect_identical(max(1L, a, na.rm = TRUE), max(1L, b, na.rm = TRUE))
    expect_setequal(a, b)
  }
})

test_that("trailing blanks before a final line feed are kept on the distinct path", {
  # 32 or more ASCII values take the distinct-value path; a value ending in
  # blanks and a line feed is not trimmed (the blanks are not trailing)
  x <- paste0("k", 1:40, "  \n")
  y <- paste0("k", 1:40, "\n")
  expect_identical(chr_rtrim(x), x)
  expect_identical(chr_rtrim(c(x, "a  ")), c(x, "a"))
  expect_true(all(chr_cmp(x, y) != 0L))
})

test_that("values padded to their length already are kept as they are", {
  x <- rep(c("ab  ", "c   ", "    "), 20)
  expect_identical(sas_as_char(x, 4), x)
  expect_identical(sas_as_char(x[1:3], 4), x[1:3])
  # the other forms take the general path: padding, cutting, NA, attributes
  expect_identical(sas_as_char(c("ab", NA), 4), c("ab  ", "    "))
  expect_identical(sas_as_char(rep("abcde", 40), 4), rep("abcd", 40))
  y <- structure(x, label = "L")
  expect_identical(sas_as_char(y, 4), x)
  # byte counts for max() and any(): the same with or without the distinct values
  v <- c(rep(c("a", "bcd", NA), 20), "été")
  expect_identical(max(chr_bytes_set(v), na.rm = TRUE), 5L)
  expect_identical(max(chr_bytes_set(v[1:60]), na.rm = TRUE), 3L)
})
