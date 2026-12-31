# Column and data-frame attributes (R/attrs.R): the accessor, the defaults,
# the format text round trip and the session -> columns -> metadata identity.

# Metadata compared without the field order and without empty
# formats/informats/labels lists (the writers of s$meta differ in both).
meta_canon <- function(m) {
  # (whether sasonr itself sorted the table stays in the session)
  m$sort_trust <- NULL
  for (f in c("formats", "informats", "labels")) {
    x <- m[[f]]
    m[[f]] <- if (length(x)) x[order(names(x))]
  }
  m <- Filter(Negate(is.null), m)
  m[order(names(m))]
}

# The values of a snapshot: attributes removed, names lower case.
snapshot_values <- function(df) {
  df[] <- lapply(df, function(x) {
    for (a in col_attr_names) {
      attr(x, a) <- NULL
    }
    x
  })
  names(df) <- tolower(names(df))
  df_attrs_set(df, list())
}

attrs_fixture_session <- function() {
  s <- sas_session()
  r <- sas_run(
    "
data a(label='Données d’essai');
  length c $5 n 4 m 3 w 8;
  format d date9. c $char5. p 8.2 w best12.;
  informat d date9. c $upcase5.;
  label c = 'Libellé é' n = 'N';
  input c $ n m d :date9. p w;
  datalines;
abc 1 2 01JAN2020 1.5 10
de 2 3 15MAR2021 2.25 20
f 2 4 . . 30
;
run;
proc sort data=a out=b nodupkey; by descending n c; run;
proc sql; create table q as select c, n from a; quit;
proc univariate data=a noprint; var p; output out=u mean=mp; run;
data e; set a; stop; run;
",
    session = s
  )
  expect_identical(r$status, "ok")
  s
}

test_that("T1: session metadata -> columns -> metadata is the identity, values unchanged", {
  s <- attrs_fixture_session()
  on.exit(sas_session_close(s))
  # every field kind is present in the fixture
  m <- lapply(s$meta, descriptor_meta)
  expect_true(all(c("a", "b", "q", "u", "e") %in% names(m)))
  expect_false(is.null(m$a$memlabel))
  expect_true(length(m$a$informats) > 0)
  expect_true(isTRUE(m$b$sortedby$nodupkey) || length(m$b$sortedby$descending) > 0)
  expect_identical(m$u$typemem, "OUT")
  for (nm in names(m)) {
    df <- get(nm, envir = s$work)
    snap <- meta_to_columns(df, s$meta[[nm]], unordered = nm %in% s$unordered)
    back <- meta_from_columns(snap)
    expect_identical(meta_canon(descriptor_meta(back)), meta_canon(m[[nm]]), label = nm)
    expect_identical(df_attrs_get(snap)$unordered, nm %in% s$unordered)
    expect_identical(snapshot_values(snap), df, label = nm)
  }
})

test_that("T1: the snapshot uses display-case names and stamps every column", {
  s <- sas_session(work = list(inp = data.frame(Age = c(1, 2), NAME = c("x", "yy"))))
  on.exit(sas_session_close(s))
  snap <- meta_to_columns(get("inp", envir = s$work), s$meta$inp)
  expect_named(snap, c("Age", "NAME"))
  expect_identical(attr(snap$Age, "sasonr.var"), "age")
  expect_identical(attr(snap$Age, "sasonr.length"), 8L)
  expect_identical(attr(snap$NAME, "sasonr.length"), 2L)
  expect_error(
    meta_to_columns(get("inp", envir = s$work)[, 2:1], s$meta$inp),
    class = "sasonr_internal_error"
  )
})

test_that("T1: a numeric descriptor keeps its length", {
  m <- new_descriptor(
    names = "x",
    disp = "X",
    types = "num",
    lengths = 8L,
    formats = list(NULL),
    informats = list(NULL),
    labels = list(NULL)
  )
  snap <- meta_to_columns(tibble::tibble(x = 1), m)
  expect_identical(attr(snap$X, "sasonr.length"), 8L)
})

test_that("T2: the legacy form is written and read", {
  local_mocked_bindings(haven_form = function() "legacy")
  a <- list(
    label = "Start",
    format = sas_fmt("date9."),
    informat = sas_fmt("yymmdd10."),
    length = 8L,
    var = "d"
  )
  x <- col_attrs_set(c(1, 2), a)
  expect_identical(attr(x, "format.sas"), "DATE9.")
  expect_identical(attr(x, "sasonr.informat"), "YYMMDD10.")
  expect_null(attr(x, "haven_meta"))
  expect_identical(col_attrs_get(x), c(a, list(type = NULL)))
})

test_that("T2: haven's meta() form is written and read", {
  skip_if_not(haven_form() == "meta")
  a <- list(
    label = "Name",
    format = sas_fmt("$char10."),
    informat = sas_fmt("$10."),
    length = 10L,
    var = "nm"
  )
  x <- col_attrs_set(c("a", "b"), a)
  expect_null(attr(x, "format.sas"))
  expect_identical(haven::meta(x)@format, "$CHAR10.")
  expect_identical(haven::meta(x)@informat, "$10.")
  expect_identical(col_attrs_get(x), c(a, list(type = NULL)))
  # written by haven itself
  y <- c(1, 2)
  haven::meta(y) <- haven::meta_var_sas(format = "DATE9.", width = 8L)
  expect_identical(col_attrs_get(y)$format, sas_fmt("date9."))
})

test_that("T2: haven_meta and format.sas that disagree fail loud", {
  skip_if_not(haven_form() == "meta")
  x <- c(1, 2)
  attr(x, "haven_meta") <- haven::meta_var_sas(format = "DATE9.")
  attr(x, "format.sas") <- "YYMMDD10."
  expect_error(col_attrs_get(x, "d"), class = "sasonr_attr_conflict")
  attr(x, "format.sas") <- "date9."
  expect_identical(col_attrs_get(x)$format, sas_fmt("date9."))
})

test_that("T2: a haven_meta attribute without a haven that reads it fails loud", {
  skip_if_not(haven_form() == "meta")
  x <- c(1, 2)
  attr(x, "haven_meta") <- haven::meta_var_sas(format = "DATE9.")
  local_mocked_bindings(haven_form = function() "legacy")
  expect_error(col_attrs_get(x, "d"), class = "sasonr_unsupported")
})

test_that("T2: writing removes stale format.sas, width and other attributes", {
  x <- c(1, 2)
  attr(x, "format.sas") <- "DATE9."
  attr(x, "width") <- 8L
  attr(x, "display_width") <- 8L
  attr(x, "sasonr.informat") <- "DATE9."
  attr(x, "label") <- "old"
  x <- col_attrs_set(x, list(format = sas_fmt("best12.")))
  expect_null(attr(x, "width"))
  expect_null(attr(x, "display_width"))
  expect_null(attr(x, "label"))
  expect_null(attr(x, "sasonr.informat"))
  expect_identical(col_attrs_get(x)$format, sas_fmt("best12."))
  if (haven_form() == "meta") {
    expect_null(attr(x, "format.sas"))
  }
  bare <- col_attrs_set(x, list())
  expect_null(attributes(bare))
})

test_that("T2: attributes are validated when read", {
  x <- c(1, 2)
  attr(x, "format.sas") <- "$CHAR8."
  expect_error(col_attrs_get(x, "x"), class = "sasonr_attr_invalid")
  y <- "a"
  attr(y, "format.sas") <- "DATE9."
  expect_error(col_attrs_get(y, "y"), class = "sasonr_attr_invalid")
  z <- c(1, 2)
  attr(z, "label") <- strrep("é", 129L)
  expect_error(col_attrs_get(z, "z"), class = "sasonr_attr_invalid")
  attr(z, "label") <- strrep("é", 128L)
  expect_identical(col_attrs_get(z)$label, strrep("é", 128L))
  n <- c(1, 2)
  attr(n, "sasonr.length") <- 2L
  expect_error(col_attrs_get(n, "n"), class = "sasonr_attr_invalid")
  ch <- "a"
  attr(ch, "sasonr.length") <- 32768L
  expect_error(col_attrs_get(ch, "ch"), class = "sasonr_attr_invalid")
  w <- c(1, 2)
  attr(w, "format.sas") <- "DATE 9."
  expect_error(col_attrs_get(w, "w"), class = "sasonr_attr_invalid")
  t <- NA
  attr(t, "sasonr.type") <- "char"
  expect_identical(col_attrs_get(t)$type, "char")
  attr(t, "sasonr.type") <- "text"
  expect_error(col_attrs_get(t, "t"), class = "sasonr_attr_invalid")
})

test_that("T2: data-frame attributes are written and read", {
  df <- tibble::tibble(x = 1)
  a <- list(
    label = "Demo",
    sortedby = list(vars = "x", descending = FALSE),
    typemem = "OUT",
    unordered = TRUE
  )
  out <- df_attrs_set(df, a)
  expect_identical(df_attrs_get(out), a)
  expect_identical(
    df_attrs_get(df_attrs_set(out, list())),
    list(label = NULL, sortedby = NULL, typemem = NULL, unordered = FALSE)
  )
})

test_that("T3: descriptor_default() counts bytes, ignores missing values and gives numbers 8", {
  expect_identical(descriptor_default("abc"), 3L)
  expect_identical(descriptor_default(c("été", "ab")), 5L)
  expect_identical(descriptor_default(c(NA_character_, NA_character_)), 1L)
  expect_identical(descriptor_default(character()), 1L)
  expect_identical(descriptor_default(c("", "")), 1L)
  expect_identical(descriptor_default(c(NA, "abcd")), 4L)
  expect_identical(descriptor_default(c(1.5, NA)), 8L)
  expect_identical(descriptor_default(1L), 8L)
})

test_that("T3: descriptor_from_df() lengths equal the earlier inline rule", {
  df <- data.frame(a = c("x", "éé", NA), b = c(1, 2, 3), c = NA_character_)
  old <- lapply(df, function(x) if (is.character(x)) max(1L, chr_bytes(x), na.rm = TRUE) else 8L)
  expect_identical(unname(descriptor_from_df(df)$len), unname(old))
  expect_identical(descriptor_from_df(df)$len$a, 4L)
})

test_that("T4: the format text round trip is the identity for every registry format", {
  reg <- utils::read.csv(
    system.file("registry", "formats.csv", package = "sasonr.functions"),
    stringsAsFactors = FALSE
  )
  texts <- character()
  for (nm in unique(reg$name)) {
    base <- if (nm == "w.d") "" else nm
    for (suffix in c(".", "12.", "10.2", ".3")) {
      if (!nzchar(base) && suffix %in% c(".", ".3")) {
        next
      }
      if (base == "$" && suffix %in% c(".", ".3")) {
        next
      }
      texts <- c(texts, paste0(base, suffix))
    }
  }
  # every text parsed once; both round trips compared once over all texts
  fs <- stats::setNames(lapply(texts, sas_fmt), texts)
  expect_identical(lapply(fs, function(f) sas_fmt(toupper(f$text))), fs)
  expect_identical(
    lapply(fs, function(f) {
      col <- if (f$char) "a" else 1
      col_attrs_get(col_attrs_set(col, list(format = f)))$format
    }),
    fs
  )
})

test_that("T4: a width-only format text reads as the width", {
  x <- c(1, 2)
  attr(x, "format.sas") <- "2"
  expect_identical(col_attrs_get(x)$format, sas_fmt("2."))
  expect_identical(col_attrs_get(x)$format$w, 2L)
  attr(x, "format.sas") <- "2."
  expect_identical(col_attrs_get(x)$format, sas_fmt("2."))
})

test_that("meta_from_columns() takes defaults for bare columns", {
  df <- tibble::tibble(Age = c(1, 2), Name = c("ab", NA))
  m <- meta_from_columns(df)
  expect_identical(m@names, c("age", "name"))
  expect_identical(m@lengths, c(8L, 2L))
  expect_identical(m@disp, c("Age", "Name"))
  expect_length(m@formats, 2L)
  expect_true(all(vapply(m@formats, is.null, NA)))
  expect_identical(m@memlabel, "")
})
