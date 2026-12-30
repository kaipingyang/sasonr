# The S7 INPUT descriptors and item-list spec (spec 25 section 4).

test_that("sas_char() and sas_num() build sas_var_spec descriptors", {
  cvar <- sas_char(length = 8, informat = "$char8.")
  expect_true(S7::S7_inherits(cvar, sas_var_spec))
  expect_identical(cvar@type, "char")
  expect_identical(cvar@length, 8L)
  expect_identical(cvar@informat, "$char8.")
  nvar <- sas_num(length = 8)
  expect_true(S7::S7_inherits(nvar, sas_var_spec))
  expect_identical(nvar@type, "num")
  expect_identical(nvar@length, 8L)
  expect_identical(sas_char(5, label = "G")@length, 5L)
  expect_identical(sas_char(length = 5, label = "G")@label, "G")
  expect_identical(sas_num(label = "Age")@label, "Age")
  expect_error(sas_num("Age"), "informat")
  expect_error(sas_var_spec(name = "1x", type = "char"), "invalid variable name")
  expect_error(sas_char(informat = "8."), "other type")
  expect_error(sas_num(informat = "$5."), "other type")
  expect_error(sas_char(cols = c(5, 2)), "cols")
  expect_error(sas_char(cols = c(1, 2), informat = "date9."), "cols")
  expect_error(sas_char(modifier = "x"), "modifier")
  expect_error(sas_num(length = 2), "3 to 8")
})

test_that("an INPUT text parses, formats and prints, and round-trips", {
  sp <- sas_input_spec("id 3. / name $20. @3 city $15. +2 zip $5.")
  expect_true(S7::S7_inherits(sp, sas_input_spec))
  expect_identical(format(sp), "id 3. / name $20. @3 city $15. +2 zip $5.")
  expect_identical(
    capture.output(print(sp)),
    c("<sas_input_spec>", "input id 3. / name $20. @3 city $15. +2 zip $5.;")
  )
  expect_identical(sas_input_spec(format(sp)), sp)

  # list, formatted, modified-list, column and pointer forms
  texts <- c(
    "trt $ resp $ cnt",
    "id $ grp $ xh :$16. xdec :$24.",
    "a $ 1-3 b $ 5-6 e $ 1-1 @10 c $3. @10 d $char4. @10 g $11. @5 h $char4.",
    "@'à' r $5. @1 s $ +1 t $2.",
    "g x @@",
    "name= $ age="
  )
  for (txt in texts) {
    spec <- sas_input_spec(txt)
    expect_identical(sas_input_spec(format(spec)), spec)
  }

  # descriptors built directly, with names supplied by the named arguments
  built <- sas_input_spec(
    id = sas_char(length = 8),
    score = sas_num(decimals = 1, cols = c(5, 8)),
    city = sas_char(cols = c(10, 14))
  )
  expect_identical(names(built@items), c("id", "score", "city"))
  expect_identical(sas_input_spec(format(built)), built)
  expect_identical(names(sas_input_spec("x $ y")@items), c("x", "y"))
  expect_error(sas_input_spec("x $ x $"), "unique")
  expect_error(sas_input_spec(id = sas_char(label = "x")), "no format or label")
  expect_identical(sas_input_spec("g x @@")@hold, "@@")
  expect_error(sas_input_spec("x #2"), "trailing input pointer")
  expect_error(sas_input_spec("a1-a9"))
})

test_that("a formatted $w. item keeps its informat and no list length", {
  sp <- sas_input_spec("x $8.")
  x <- sp@items$x
  expect_identical(x@type, "char")
  expect_identical(x@informat, "$8.")
  expect_null(x@length)
  expect_identical(format(sp), "x $8.")
  expect_identical(sas_input_spec(format(sp)), sp)

  sp2 <- sas_input_spec("x $char4.")
  expect_identical(sp2@items$x@informat, "$char4.")
  expect_null(sp2@items$x@length)
  expect_identical(format(sp2), "x $char4.")
})

test_that("INPUT pointer controls keep their order", {
  texts <- c("a / / b", "#2 / x", "+1 +2 x", "+2 @3 x")
  for (txt in texts) {
    sp <- sas_input_spec(txt)
    expect_identical(format(sp), txt)
    expect_identical(sas_input_spec(format(sp)), sp)
  }
  kind <- function(sp, nm) {
    vapply(sp@items[[nm]]@pointers, function(p) p$kind, "")
  }
  expect_identical(kind(sas_input_spec("a / / b"), "b"), c("next", "next"))
  expect_identical(kind(sas_input_spec("#2 / x"), "x"), c("line", "next"))
  expect_identical(kind(sas_input_spec("+1 +2 x"), "x"), c("skip", "skip"))
  expect_identical(kind(sas_input_spec("+2 @3 x"), "x"), c("skip", "at"))
  expect_null(sas_input_spec("#2 / x")@items$x@line)
  expect_null(sas_input_spec("+1 +2 x")@items$x@skip)

  direct <- sas_input_spec(x = sas_char(line = "+2"))
  expect_identical(format(direct), "/ / x $")
  expect_identical(sas_input_spec(format(direct)), direct)
})

test_that("sas_run() reads the pointer programs the same after format()", {
  run_input <- function(txt, lines) {
    code <- paste0(
      "data d; input ",
      txt,
      "; datalines;\n",
      paste(lines, collapse = "\n"),
      "\n;\nrun;"
    )
    sas_run(code)$work$d
  }
  cases <- list(
    list(
      txt = "a / / b",
      lines = c("1", "2", "3", "4", "5", "6", "7", "8"),
      expect = list(a = c(1, 4), b = c(3, 6))
    ),
    list(
      txt = "#2 / x $1.",
      lines = c("abcd", "efgh", "ijkl", "mnop"),
      expect = list(x = "i")
    ),
    list(
      txt = "+1 +2 x $1.",
      lines = c("abcd", "wxyz"),
      expect = list(x = c("d", "z"))
    ),
    list(
      txt = "+2 @3 x $1.",
      lines = c("abcdef", "wxyzab"),
      expect = list(x = c("c", "y"))
    )
  )
  for (cs in cases) {
    original <- run_input(cs$txt, cs$lines)
    formatted <- run_input(format(sas_input_spec(cs$txt)), cs$lines)
    expect_identical(formatted, original)
    for (nm in names(cs$expect)) {
      expect_identical(original[[nm]], cs$expect[[nm]])
    }
  }
})

test_that("named INPUT is only accepted in the item-list text path", {
  expect_error(
    sas_parse("data _null_; input name= $ age=; run;"),
    "named INPUT"
  )
  sp <- sas_input_spec("name= $ age=")
  expect_true(sp@items$name@named)
  expect_true(sp@items$age@named)
  expect_identical(format(sp), "name= $ age=")
  expect_identical(sas_input_spec(format(sp)), sp)
  expect_error(sas_input_spec("a= 1-3"), "column")
  expect_error(sas_input_spec("a= $ 1-3"), "column")
})

test_that("sas_attrs() rejects INPUT-only descriptor fields", {
  expect_error(
    sas_attrs(x = sas_var_spec(name = "x", type = "char")),
    "not `name`"
  )
  expect_error(sas_attrs(x = sas_char(cols = c(1, 2))), "not `cols`")
  expect_error(sas_attrs(x = sas_num(decimals = 1)), "not `decimals`")
  expect_error(sas_attrs(x = sas_char(modifier = ":")), "not `modifier`")
  expect_error(sas_attrs(x = sas_num(at = 3)), "input pointer")
  expect_error(sas_attrs(x = sas_char(line = "+2")), "input pointer")
  expect_error(sas_attrs(x = sas_num(skip = 2)), "input pointer")
  expect_error(sas_attrs(x = sas_char(after = "x")), "input pointer")
  expect_error(
    sas_attrs(x = sas_var_spec(type = "char", named = TRUE)),
    "not `named`"
  )
  expect_true(inherits(sas_attrs(g = sas_char(length = 5, label = "G")), "sasonr_attrs"))
})
