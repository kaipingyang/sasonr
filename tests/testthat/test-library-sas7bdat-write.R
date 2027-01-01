# The .sas7bdat writer (sas7bdat_write.cpp with the included ReadStat
# (sasonr reads ASCII names, labels and values only: non-ASCII values are
# read back with haven, the non-ASCII label is in the fixture.)
# writer): members written and read back by sasonr and by haven.

skip_without_reader <- function() {
  testthat::skip_if_not(haven_form() == "meta", "reading needs haven 2.6.0 or later")
}

num_bytes <- function(x) writeBin(as.double(x), raw())

plain <- function(x) {
  attributes(x) <- NULL
  x
}

# The descriptor of a frame as lib_write_sas7bdat() takes it: `len` for the
# character columns, formats/informats/labels as named lists of text.
frame_meta <- function(df, len, formats = list(), informats = list(), labels = list()) {
  vars <- names(df)
  spec <- function(l, v) if (is.null(l[[v]])) NULL else list(text = l[[v]])
  new_descriptor(
    names = vars,
    disp = vars,
    types = vapply(df, function(x) if (is.character(x)) "char" else "num", "", USE.NAMES = FALSE),
    lengths = vapply(
      vars,
      function(v) if (is.character(df[[v]])) as.integer(len[[v]]) else 8L,
      1L,
      USE.NAMES = FALSE
    ),
    formats = lapply(vars, function(v) spec(formats, v)),
    informats = lapply(vars, function(v) spec(informats, v)),
    labels = lapply(vars, function(v) labels[[v]])
  )
}

test_that("a written member reads back with its values and attributes", {
  skip_without_reader()
  d <- withr::local_tempdir()
  code <- paste0(
    "libname out '",
    d,
    "';\n",
    "data orig;\n",
    "  length s $12 u $8 w1 $1 big $32767;\n",
    "  format n 8.2 dt date9. s $char12.;\n",
    "  informat dt date9. s $12.;\n",
    "  label n = 'Num label' s = 'Char label' big = 'Big';\n",
    "  n = 1.5; s = 'abc'; u = 'abcdefgh'; w1 = 'a'; big = 'x'; dt = 22000; output;\n",
    "  n = .; s = ''; u = ''; w1 = ''; big = ''; dt = .; output;\n",
    "  n = .A; s = '   lead'; u = 'naive'; output;\n",
    "  n = .Z; s = '   '; output;\n",
    "  n = ._; output;\n",
    "  n = -0; output;\n",
    "  n = 1e300; output;\n",
    "  n = 0.1; big = repeat('y', 32766); output;\n",
    "run;\n",
    "data out.cases; set orig; run;\n",
    "data out.empty; set orig; stop; run;\n"
  )
  r <- sas_run(code)
  r2 <- sas_run(paste0(
    "libname in '",
    d,
    "';\ndata back; set in.cases; run;\ndata back0; set in.empty; run;"
  ))
  orig <- r$work$orig
  back <- r2$work$back
  expect_identical(names(back), names(orig))
  for (v in names(orig)) {
    if (is.character(orig[[v]])) {
      expect_identical(back[[v]], orig[[v]], label = v)
    } else {
      expect_identical(num_bytes(back[[v]]), num_bytes(orig[[v]]), label = v)
    }
  }
  expect_identical(nrow(r2$work$back0), 0L)
  expect_identical(names(r2$work$back0), names(orig))
  mo <- r$meta$orig
  fmt_text <- function(l) lapply(l, function(f) if (is.null(f)) "" else toupper(f$text))
  for (mb in list(r2$meta$back, r2$meta$back0)) {
    expect_identical(mb@names, mo@names)
    expect_identical(mb@types, mo@types)
    expect_identical(mb@lengths, mo@lengths)
    expect_identical(mb@labels, mo@labels)
    expect_identical(fmt_text(mb@formats), fmt_text(mo@formats))
    expect_identical(fmt_text(mb@informats), fmt_text(mo@informats))
  }

  # haven reads the same file
  h <- haven::read_sas(file.path(d, "cases.sas7bdat"))
  expect_identical(tolower(names(h)), names(orig))
  names(h) <- toupper(names(h))
  expect_identical(plain(h$S), sub(" +$", "", orig$s))
  expect_identical(plain(h$U), c("abcdefgh", "", rep("naive", 6)))
  expect_identical(nchar(h$BIG, "bytes"), c(1L, rep(0L, 6), 32767L))
  expect_identical(
    haven::na_tag(h$N),
    c(NA, NA, "a", "z", "_", NA, NA, NA)
  )
  expect_identical(num_bytes(h$N[c(1, 6:8)]), num_bytes(c(1.5, -0, 1e300, 0.1)))
  expect_true(is.na(h$N[2]))
  expect_identical(haven::meta(h$N)@format, "8.2")
  expect_identical(sub("\\.$", "", haven::meta(h$DT)@format), "DATE9")
  expect_identical(sub("\\.$", "", haven::meta(h$DT)@informat), "DATE9")
  expect_identical(sub("\\.$", "", haven::meta(h$S)@format), "$CHAR12")
  expect_identical(haven::meta(h$S)@width, 12L)
  expect_identical(haven::meta(h$U)@width, 8L)
  expect_identical(haven::meta(h$W1)@width, 1L)
  expect_identical(haven::meta(h$BIG)@width, 32767L)
  expect_identical(attr(h$N, "label"), "Num label")
  expect_identical(attr(h$S, "label"), "Char label")
})

test_that("values the DATA step cannot hold are written as haven writes them", {
  skip_without_reader()
  d <- withr::local_tempdir()
  f <- file.path(d, "t.sas7bdat")
  df <- data.frame(
    x = c(Inf, -Inf, NaN, NA, 2),
    s = c("ab   ", "   ", NA, "\u00e9\u00e9", "abc"),
    stringsAsFactors = FALSE
  )
  lib_write_sas7bdat(df, frame_meta(df, list(s = 4L)), f, "out.t")
  h <- haven::read_sas(f)
  expect_true(all(is.na(h$x[1:4])))
  expect_identical(haven::na_tag(h$x), rep(NA_character_, 5))
  expect_identical(h$x[5], 2)
  expect_identical(plain(h$s), c("ab", "", "", "\u00e9\u00e9", "abc"))
  expect_identical(haven::meta(h$s)@width, 4L)

  # multibyte values up to the width, in bytes
  df <- data.frame(s = c("\u00e9\u65e5\u672c", "na\u00efve  ", "\u65e5"), stringsAsFactors = FALSE)
  lib_write_sas7bdat(df, frame_meta(df, list(s = 8L)), f, "out.t")
  h <- haven::read_sas(f)
  expect_identical(plain(h$s), c("\u00e9\u65e5\u672c", "na\u00efve", "\u65e5"))
  expect_identical(haven::meta(h$s)@width, 8L)

  # a value longer than the width widens the variable, with haven's warning
  df <- data.frame(s = c("abcdef", "ab"), stringsAsFactors = FALSE)
  expect_warning(
    lib_write_sas7bdat(df, frame_meta(df, list(s = 3L)), f, "out.t"),
    "longer than user width 3. Width set to 6"
  )
  h <- haven::read_sas(f)
  expect_identical(plain(h$s), c("abcdef", "ab"))
  expect_identical(haven::meta(h$s)@width, 6L)
})

test_that("a value that is not valid UTF-8 fails loud and writes nothing", {
  d <- withr::local_tempdir()
  f <- file.path(d, "t.sas7bdat")
  bad <- rawToChar(as.raw(c(0x61, 0xff, 0x62)))
  for (enc in c("UTF-8", "unknown", "bytes")) {
    df <- data.frame(s = c("ok", bad), stringsAsFactors = FALSE)
    Encoding(df$s) <- enc
    expect_error(
      lib_write_sas7bdat(df, frame_meta(df, list(s = 4L)), f, "out.t"),
      "writing OUT.T: the value in row 2 of s is not valid UTF-8",
      class = "sasonr_unsupported"
    )
    expect_length(list.files(d), 0L)
  }
})

# Fixed-timestamp fixture: layout stability is checked without any stored
# cross-host byte digest (host/build strings in header bytes 224..288, header
# timestamps and their derived salts at 169..182, 297..312, 337..342, and the
# meta-page subheader pointer offsets and data-row positions all vary by
# build). Instead two writes with the same fixed timestamp must be byte
# identical, the fixed 160-byte header prefix before timestamps must match
# haven::write_sas() of the same layout, and values/attributes read back the
# same through both our own reader and haven::read_sas().
test_that("a fixed member is deterministic and reads back identically", {
  skip_without_reader()
  withr::local_envvar(TZ = "UTC")
  d <- withr::local_tempdir()
  f <- file.path(d, "fixed.sas7bdat")
  f2 <- file.path(d, "fixed2.sas7bdat")
  fh <- file.path(d, "havenref.sas7bdat")
  na <- lib_tagged_na()
  cols <- list(
    c(1.5, NA, -0, na[3L], na[1L], 1e300),
    c("ab", "cd", NA, "", "x y", "abcd")
  )
  write_fixed <- function(path) {
    sas7bdat_write_cpp(
      cols,
      c("x", "s"),
      c(8L, 4L),
      c("8.2", NA),
      c(NA, "$4"),
      c("X value", "S label"),
      path,
      1767225600,
      TRUE
    )
  }
  write_fixed(f)
  write_fixed(f2)
  expect_identical(file.size(f), 131072)
  bytes <- readBin(f, "raw", file.size(f))
  # two fixed-timestamp writes on this host are byte-identical
  expect_identical(bytes, readBin(f2, "raw", file.size(f2)))

  # fixed header signature/layout prefix (before timestamps at 169) equals haven
  df <- data.frame(
    x = as.numeric(cols[[1]]),
    s = cols[[2]],
    stringsAsFactors = FALSE
  )
  suppressWarnings(haven::write_sas(df, fh))
  hbytes <- readBin(fh, "raw", file.size(fh))
  expect_identical(bytes[seq_len(160L)], hbytes[seq_len(160L)])

  # package's own reader (libname read into a data set) round trip
  r2 <- sas_run(paste0("libname rd '", d, "'; data back; set rd.fixed; run;"))
  expect_identical(r2$status, "ok")
  back <- r2$work$back
  expect_identical(names(back), c("x", "s"))
  keep <- c(1L, 2L, 3L, 6L)
  expect_identical(is.na(back$x), is.na(cols[[1]]))
  expect_identical(num_bytes(back$x[keep]), num_bytes(cols[[1]][keep]))
  expect_identical(sub(" +$", "", back$s), c("ab", "cd", "", "", "x y", "abcd"))
  fmt_text <- function(l) {
    lapply(l, function(x) if (is.null(x)) "" else sub("\\.$", "", toupper(x$text)))
  }
  mb <- r2$meta$back
  expect_identical(mb@types, c("num", "char"))
  expect_identical(mb@lengths, c(8L, 4L))
  expect_identical(unlist(mb@labels, use.names = FALSE), c("X value", "S label"))
  expect_identical(unlist(fmt_text(mb@formats), use.names = FALSE), c("8.2", ""))
  expect_identical(unlist(fmt_text(mb@informats), use.names = FALSE), c("", "$4"))

  # haven reads the same member back with values, types, labels, formats, lengths
  h <- haven::read_sas(f)
  expect_identical(tolower(names(h)), c("x", "s"))
  expect_true(is.numeric(h$x) && is.character(h$s))
  expect_identical(is.na(h$x), is.na(cols[[1]]))
  expect_identical(num_bytes(as.numeric(h$x[keep])), num_bytes(cols[[1]][keep]))
  expect_identical(haven::na_tag(h$x), haven::na_tag(cols[[1]]))
  expect_identical(plain(h$s), c("ab", "cd", "", "", "x y", "abcd"))
  expect_identical(attr(h$x, "label", exact = TRUE), "X value")
  expect_identical(attr(h$s, "label", exact = TRUE), "S label")
  expect_identical(sub("\\.$", "", haven::meta(h$x)@format), "8.2")
  expect_identical(sub("\\.$", "", haven::meta(h$s)@informat), "$4")
  expect_identical(haven::meta(h$x)@width, 8L)
  expect_identical(haven::meta(h$s)@width, 4L)
})
