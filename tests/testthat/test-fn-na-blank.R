# A character NA given to the function layer is the blank value: SAS has no
# character missing value apart from blank, so sas_fn_*(NA_character_) gives
# the result of a blank argument (R/zzz_fn_layer.R, fn_layer_na_any()).

# One call per character argument of every function with one: the function,
# its arguments and the position of the argument that is replaced.
na_blank_calls <- list(
  list("anyalnum", list("a1!", -3), 1L),
  list("anyalpha", list("ab12", 3), 1L),
  list("anydigit", list("1a2", 2), 1L),
  list("anylower", list("aBc", -2), 1L),
  list("anyprint", list("abc", 2), 1L),
  list("anypunct", list("a!b?", 3), 1L),
  list("anyspace", list("a b c", 3), 1L),
  list("anyupper", list("AbC", -2), 1L),
  list("cat", list("a", " b ", "c "), 1L),
  list("cat", list("a", " b ", "c "), 2L),
  list("cat", list("a", " b ", "c "), 3L),
  list("cats", list(" a ", "b ", " c"), 1L),
  list("cats", list(" a ", "b ", " c"), 2L),
  list("cats", list(" a ", "b ", " c"), 3L),
  list("catt", list(" a ", "b ", " c"), 1L),
  list("catt", list(" a ", "b ", " c"), 2L),
  list("catt", list(" a ", "b ", " c"), 3L),
  list("catx", list(",", "a", " ", "   ", "b"), 1L),
  list("catx", list(",", "a", " ", "   ", "b"), 2L),
  list("catx", list(",", "a", " ", "   ", "b"), 3L),
  list("catx", list(",", "a", " ", "   ", "b"), 4L),
  list("catx", list(",", "a", " ", "   ", "b"), 5L),
  list("cdf", list("BINOMIAL", 3, 0.5, 10), 1L),
  list("char", list("abcdef", 3), 1L),
  list("choosec", list(2, "a", "b", "c"), 2L),
  list("choosec", list(2, "a", "b", "c"), 3L),
  list("choosec", list(2, "a", "b", "c"), 4L),
  list("cmiss", list(1, NA_real_, "a", ""), 3L),
  list("cmiss", list(1, NA_real_, "a", ""), 4L),
  list("coalescec", list("", "b", "c"), 1L),
  list("coalescec", list("", "b", "c"), 2L),
  list("coalescec", list("", "b", "c"), 3L),
  list("compare", list("ABC", "abc", "i"), 1L),
  list("compare", list("ABC", "abc", "i"), 2L),
  list("compare", list("ABC", "abc", "i"), 3L),
  list("compbl", list("a   b    c"), 1L),
  list("compress", list("a1 b2", "", "d"), 1L),
  list("compress", list("a1 b2", "", "d"), 2L),
  list("compress", list("a1 b2", "", "d"), 3L),
  list("constant", list("EXACTINT", 4), 1L),
  list("count", list("Banana", "b", "i"), 1L),
  list("count", list("Banana", "b", "i"), 2L),
  list("count", list("Banana", "b", "i"), 3L),
  list("countc", list("aBc", "b", "i"), 1L),
  list("countc", list("aBc", "b", "i"), 2L),
  list("countc", list("aBc", "b", "i"), 3L),
  list("countw", list("a,b,,c", ",", "m"), 1L),
  list("countw", list("a,b,,c", ",", "m"), 2L),
  list("countw", list("a,b,,c", ",", "m"), 3L),
  list("datdif", list(1.5, 3.7, "ACT/ACT"), 3L),
  list("dequote", list("\"abc\""), 1L),
  list("exist", list("work.present", "ANY"), 1L),
  list("exist", list("work.present", "ANY"), 2L),
  list("find", list("abc", "B", "i", 1), 1L),
  list("find", list("abc", "B", "i", 1), 2L),
  list("find", list("abc", "B", "i", 1), 3L),
  list("findc", list("abc", "B", "i", 2), 1L),
  list("findc", list("abc", "B", "i", 2), 2L),
  list("findc", list("abc", "B", "i", 2), 3L),
  list("findw", list("one two three two", "two", " ,", "e", 6), 1L),
  list("findw", list("one two three two", "two", " ,", "e", 6), 2L),
  list("findw", list("one two three two", "two", " ,", "e", 6), 3L),
  list("findw", list("one two three two", "two", " ,", "e", 6), 4L),
  list("first", list("abc"), 1L),
  list("ifc", list(NA_real_, "yes", "no", "miss"), 2L),
  list("ifc", list(NA_real_, "yes", "no", "miss"), 3L),
  list("ifc", list(NA_real_, "yes", "no", "miss"), 4L),
  list("index", list("abcabc", "bc"), 1L),
  list("index", list("abcabc", "bc"), 2L),
  list("indexc", list("abc", "xyz", "zzz", "a"), 1L),
  list("indexc", list("abc", "xyz", "zzz", "a"), 2L),
  list("indexc", list("abc", "xyz", "zzz", "a"), 3L),
  list("indexc", list("abc", "xyz", "zzz", "a"), 4L),
  list("indexw", list("a;b;c", "b", ";"), 1L),
  list("indexw", list("a;b;c", "b", ";"), 2L),
  list("indexw", list("a;b;c", "b", ";"), 3L),
  list("input", list("1", "8."), 1L),
  list("input", list("1", "8."), 2L),
  list("inputc", list("abcdef", "$char.", 2), 1L),
  list("inputc", list("abcdef", "$char.", 2), 2L),
  list("inputn", list("12345", "8.", 5, 2), 1L),
  list("inputn", list("12345", "8.", 5, 2), 2L),
  list("intck", list("month", 0, 40, "c"), 1L),
  list("intck", list("month", 0, 40, "c"), 4L),
  list("intnx", list("month", NA_real_, 1), 1L),
  list("klength", list("abc  "), 1L),
  list("ksubstr", list("abcdef", 2, 3), 1L),
  list("left", list("  abc"), 1L),
  list("length", list("abc  "), 1L),
  list("lengthc", list("abc  "), 1L),
  list("lengthm", list("abc  "), 1L),
  list("lengthn", list("abc  "), 1L),
  list("logcdf", list("BINOMIAL", 3, 0.5, 10), 1L),
  list("logpdf", list("BINOMIAL", 3, 0.5, 10), 1L),
  list("logsdf", list("T", 1, 3), 1L),
  list("lowcase", list("ABC def"), 1L),
  list("missing", list(""), 1L),
  list("notalnum", list("a!b", -3), 1L),
  list("notalpha", list("a1b", 3), 1L),
  list("notdigit", list("1a2b", -3), 1L),
  list("notlower", list("aBc", 3), 1L),
  list("notprint", list("abc", 2), 1L),
  list("notpunct", list("a!b", 2), 1L),
  list("notspace", list("a  b", 2), 1L),
  list("notupper", list("aBC", -3), 1L),
  list("nvalid", list("my var", "v7"), 1L),
  list("nvalid", list("my var", "v7"), 2L),
  list("pdf", list("BINOMIAL", 3, 0.5, 10), 1L),
  list("propcase", list("a-b c", "-"), 1L),
  list("propcase", list("a-b c", "-"), 2L),
  list("prxchange", list("s/a/X/", -1, "banana"), 1L),
  list("prxchange", list("s/a/X/", -1, "banana"), 3L),
  list("prxmatch", list("/b+/", "abbc"), 1L),
  list("prxmatch", list("/b+/", "abbc"), 2L),
  list("putc", list("abc", "$5.", 2), 1L),
  list("putc", list("abc", "$5.", 2), 2L),
  list("putn", list(3.14159, "8.", 8, 3), 2L),
  list("quantile", list("BINOMIAL", 0.5, 0.5, 10), 1L),
  list("quote", list("abc", "'"), 1L),
  list("quote", list("abc", "'"), 2L),
  list("rank", list("A"), 1L),
  list("repeat", list("ab", 2), 1L),
  list("reverse", list("abc"), 1L),
  list("right", list("abc  "), 1L),
  list("scan", list("a b", 1, " ", "m", 2), 1L),
  list("scan", list("a b", 1, " ", "m", 2), 3L),
  list("scan", list("a b", 1, " ", "m", 2), 4L),
  list("sdf", list("F", 4, 2, 10), 1L),
  list("strip", list("  a b  "), 1L),
  list("substr", list("abc", 1, 2), 1L),
  list("substrn", list("abcdef", 2, 3), 1L),
  list("translate", list("abc", "X", "a", "Y", "b"), 1L),
  list("translate", list("abc", "X", "a", "Y", "b"), 2L),
  list("translate", list("abc", "X", "a", "Y", "b"), 3L),
  list("translate", list("abc", "X", "a", "Y", "b"), 4L),
  list("translate", list("abc", "X", "a", "Y", "b"), 5L),
  list("transtrn", list("banana", "an", "AN"), 1L),
  list("transtrn", list("banana", "an", "AN"), 2L),
  list("transtrn", list("banana", "an", "AN"), 3L),
  list("tranwrd", list("banana", "an", "AN"), 1L),
  list("tranwrd", list("banana", "an", "AN"), 2L),
  list("tranwrd", list("banana", "an", "AN"), 3L),
  list("trim", list("abc  "), 1L),
  list("trimn", list("abc  "), 1L),
  list("upcase", list("abc Def"), 1L),
  list("verify", list("abc", "a", "b", "c"), 1L),
  list("verify", list("abc", "a", "b", "c"), 2L),
  list("verify", list("abc", "a", "b", "c"), 3L),
  list("verify", list("abc", "a", "b", "c"), 4L),
  list("week", list(21000.25, "u"), 2L),
  list("whichc", list("b", "a", "b", "c"), 1L),
  list("whichc", list("b", "a", "b", "c"), 2L),
  list("whichc", list("b", "a", "b", "c"), 3L),
  list("whichc", list("b", "a", "b", "c"), 4L),
  list("yrdif", list(0, 400, "ACT/360"), 3L)
)

# The result of sas_fn_<fn>() with argument `k` of `args` replaced by `v`: the
# value (or the class of the error) and the NOTEs of its data errors.
na_blank_run <- function(fn, args, k, v) {
  f <- getExportedValue("sasonr.functions", paste0("sas_fn_", fn))
  args[[k]] <- v
  notes <- character()
  val <- tryCatch(
    withCallingHandlers(
      do.call(f, args),
      sasonr_data_error = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      warning = function(w) invokeRestart("muffleWarning")
    ),
    error = function(e) structure(class(e)[1], class = "na_blank_error")
  )
  list(value = val, notes = notes)
}

test_that("a character NA argument gives the result of a blank argument", {
  withr::local_options(sasonr.strict = FALSE)
  for (cl in na_blank_calls) {
    info <- sprintf("%s argument %d", cl[[1]], cl[[3]])
    expect_identical(
      na_blank_run(cl[[1]], cl[[2]], cl[[3]], NA_character_),
      na_blank_run(cl[[1]], cl[[2]], cl[[3]], " "),
      info = info
    )
    # NA within a vector: the blank value in that element only
    v <- c(cl[[2]][[cl[[3]]]], NA_character_)
    expect_identical(
      na_blank_run(cl[[1]], cl[[2]], cl[[3]], v),
      na_blank_run(cl[[1]], cl[[2]], cl[[3]], c(v[1], " ")),
      info = info
    )
  }
})

# Calls where the empty string "" is not the blank value: "" is the
# zero-length value (as TRIMN returns it), a blank value has length 1.
na_blank_zero_length <- c(
  "cat:1",
  "cat:2",
  "catx:1",
  "compress:2",
  "findw:3",
  "index:2",
  "lengthc:1",
  "lengthm:1",
  "notalnum:1",
  "notdigit:1",
  "notupper:1",
  "propcase:2",
  "quote:1",
  "scan:3",
  "transtrn:3",
  "tranwrd:2",
  "verify:1"
)

test_that("a character NA argument gives the result of an empty string, trailing blanks aside", {
  withr::local_options(sasonr.strict = FALSE)
  rtrim <- function(x) if (is.character(x)) sub(" +$", "", x) else x
  for (cl in na_blank_calls) {
    key <- sprintf("%s:%d", cl[[1]], cl[[3]])
    if (key %in% na_blank_zero_length) {
      next
    }
    a <- na_blank_run(cl[[1]], cl[[2]], cl[[3]], NA_character_)
    b <- na_blank_run(cl[[1]], cl[[2]], cl[[3]], "")
    expect_identical(rtrim(a$value), rtrim(b$value), info = key)
  }
})

test_that("the documented examples of a character NA argument", {
  expect_identical(sas_fn_cats(c("a", NA), "b"), c("ab", "b"))
  expect_identical(sas_fn_upcase(NA_character_), " ")
  expect_identical(sas_fn_upcase(c("a", NA)), c("A", " "))
  expect_identical(sas_fn_length(NA_character_), 1)
  expect_identical(sas_fn_lengthn(NA_character_), 0)
  expect_identical(sas_fn_missing(NA_character_), 1)
  expect_identical(sas_fn_index(NA_character_, "a"), 0)
  expect_identical(sas_fn_index("a b", NA_character_), 2)
  expect_identical(sas_fn_coalescec(NA_character_, "b"), "b")
  expect_identical(sas_fn_put(NA_character_, "$3."), "   ")
  expect_identical(sas_fn_input(NA_character_, "8."), NA_real_)
  # a numeric NA stays the numeric missing value
  expect_identical(sas_fn_missing(NA_real_), 1)
  expect_identical(sas_fn_cats(NA_real_, "b"), ".b")
})

test_that("character NA through fn_call() and inside a submission", {
  expect_identical(
    fn_call("notalnum", sas_fn_notalnum, c("a", NA_character_)),
    fn_call("notalnum", sas_fn_notalnum, c("a", " "))
  )
  expect_identical(sas_fn_lag(c("a", NA, "b")), sas_fn_lag(c("a", " ", "b")))
  r <- sas_run("data a; length x $3; x = ''; r1 = lengthc(x); r2 = upcase(x); run;")
  expect_identical(r$work$a$r1, 3)
})

# The value layer (R/values.R): one call per character argument.
na_blank_value_calls <- list(
  list("sas_eq", list("a", "b"), 1L),
  list("sas_eq", list("a", "b"), 2L),
  list("sas_eq", list("ab", "a", colon = TRUE), 1L),
  list("sas_eq", list("ab", "a", colon = TRUE), 2L),
  list("sas_ne", list("a", "b"), 1L),
  list("sas_lt", list("a", "b"), 1L),
  list("sas_le", list("a", "b"), 2L),
  list("sas_gt", list("a", "b"), 1L),
  list("sas_ge", list("a", "b"), 2L),
  list("sas_in", list("a", c("a", "b")), 1L),
  list("sas_in", list("a", c("a", "b")), 2L),
  list("sas_between", list("b", "a", "c"), 1L),
  list("sas_between", list("b", "a", "c"), 2L),
  list("sas_between", list("b", "a", "c"), 3L),
  list("sas_concat", list("a", "b"), 1L),
  list("sas_concat", list("a", "b"), 2L),
  list("sas_max_op", list("a", "b"), 1L),
  list("sas_min_op", list("a", "b"), 2L),
  list("sas_first", list(c("a", "b", "b")), 1L),
  list("sas_last", list(c("a", "b", "b")), 1L),
  list("sas_as_char", list("ab", 3), 1L),
  list("sas_as_char", list("ab", c(1, 3)), 1L)
)

test_that("the value layer reads a character NA as the blank value", {
  for (cl in na_blank_value_calls) {
    f <- getExportedValue("sasonr.functions", cl[[1]])
    k <- cl[[3]]
    with_na <- cl[[2]]
    with_na[[k]][length(with_na[[k]])] <- NA_character_
    with_blank <- cl[[2]]
    with_blank[[k]][length(with_blank[[k]])] <- " "
    expect_identical(do.call(f, with_na), do.call(f, with_blank), info = paste(cl[[1]], k))
  }
})

test_that("a logical NA is read by the type of its argument", {
  withr::local_options(sasonr.strict = FALSE)
  for (cl in na_blank_calls) {
    info <- sprintf("%s argument %d", cl[[1]], cl[[3]])
    ty <- sasonr.functions:::fn_layer_arg_types[[cl[[1]]]] %||%
      sasonr.functions:::registry_arg_types(cl[[1]], length(cl[[2]]))
    ty <- ty[min(cl[[3]], length(ty))]
    got <- na_blank_run(cl[[1]], cl[[2]], cl[[3]], NA)
    if (identical(ty, "char")) {
      # a character argument: the blank value
      expect_identical(got, na_blank_run(cl[[1]], cl[[2]], cl[[3]], " "), info = info)
    } else if (identical(ty, "num")) {
      expect_identical(got, na_blank_run(cl[[1]], cl[[2]], cl[[3]], NA_real_), info = info)
    } else {
      # either type: the result when both readings agree, else fails loud
      as_blank <- na_blank_run(cl[[1]], cl[[2]], cl[[3]], " ")
      as_missing <- na_blank_run(cl[[1]], cl[[2]], cl[[3]], NA_real_)
      want <- if (identical(as_blank, as_missing) && !inherits(as_blank$value, "na_blank_error")) {
        as_blank
      } else {
        # fails loud (class sasonr_na_either, a sasonr_unsupported error)
        list(value = structure("sasonr_na_either", class = "na_blank_error"), notes = character())
      }
      expect_identical(got, want, info = info)
    }
  }
  expect_identical(sas_fn_missing(NA), 1)
  expect_identical(sas_fn_cmiss(NA, "a"), 1)
  expect_identical(sas_fn_length(NA), 1)
  expect_identical(sas_fn_index(NA, "a"), 0)
  expect_identical(sas_fn_upcase(c(NA, NA)), c(" ", " "))
  expect_identical(sas_fn_abs(NA), NA_real_)
  expect_identical(sas_fn_substr("abc", 2, NA), suppressWarnings(sas_fn_substr("abc", 2, NA_real_)))
  expect_error(sas_fn_cats(NA, "b"), class = "sasonr_unsupported")
  expect_error(sas_fn_lag(c(NA, NA)), class = "sasonr_unsupported")
  expect_identical(sas_fn_dif(c(NA, NA)), c(NA_real_, NA_real_))
  expect_identical(sas_fn_week(NA), sas_fn_week(NA_real_))
  # PUT: the format decides
  expect_identical(sas_fn_put(NA, "$3."), sas_fn_put(" ", "$3."))
  expect_identical(sas_fn_put(NA, "8."), sas_fn_put(NA_real_, "8."))
  expect_identical(sas_fn_put(c(NA, NA), sas_fmt_text("$char2.")), c("  ", "  "))
  # a logical vector with values and NA in a character argument fails loud
  expect_error(sas_fn_upcase(c(TRUE, NA)), class = "sasonr_unsupported")
  # a character NA in a numeric argument is an error, not a blank
  expect_error(sas_fn_substr("abc", NA_character_), class = "sasonr_error")
})
