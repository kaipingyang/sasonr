# Log messages of the strict log layer: the PROC FORMAT "has been output"
# NOTEs, the numbered syntax ERRORs of a SET option and of `x = 1 + ;`, the
# checks PROC SQL still makes under NOEXEC and the "<>" MAX NOTE.

echo_log <- function(r) as.character(sas_log(r, echo = TRUE))

test_that("PROC FORMAT writes one NOTE per definition after its statement", {
  r <- sas_run(
    "proc format;\n  value $g 'A'='a';\n  invalue rd\n    'X' = 1;\n  value n 1='one';\nrun;"
  )
  l <- echo_log(r)
  expect_identical(
    grep("has been output", l, value = TRUE),
    c(
      "NOTE: Format $G has been output.",
      "NOTE: Informat RD has been output.",
      "NOTE: Format N has been output."
    )
  )
  # each NOTE follows the line of its semicolon
  at <- grep("has been output", l)
  expect_match(l[at[1] - 1L], "value $g", fixed = TRUE)
  expect_match(l[at[2] - 1L], "'X' = 1;", fixed = TRUE)
  expect_match(l[at[3] - 1L], "value n", fixed = TRUE)
  r <- sas_run("options nonotes;\nproc format;\n  value n 1='one';\nrun;")
  expect_false(any(grepl("has been output", msgs(r))))
})

test_that("a word with = in the SET statement is ERROR 22-322 and 76-322", {
  r <- sas_run("data a; x = 1; run;\ndata b;\n  set a\n  y = 2;\nrun;", on_error = "sas")
  m <- msgs(r)
  expect_true(any(grepl("^ERROR 22-322: Syntax error, expecting one of the following: a name", m)))
  expect_true(any(grepl("KEYRESET, KEYS, NOBS, OPEN, POINT, _DATA_, _LAST_, _NULL_\\.", m)))
  expect_true("ERROR 76-322: Syntax error, statement will be ignored." %in% m)
  expect_false(any(grepl("expected a data set name", m)))
})

test_that("a missing right operand of + in an assignment is ERROR 22-322", {
  r <- sas_run("data a;\n  x = 1 + ;\nrun;", on_error = "sas")
  m <- msgs(r)
  expect_true(any(grepl(
    "^ERROR 22-322: Syntax error, expecting one of the following: a name, a quoted string, a numeric constant",
    m
  )))
  expect_true(any(grepl("a missing value, INPUT, PUT\\.$", m)))
  expect_false("ERROR 76-322: Syntax error, statement will be ignored." %in% m)
})

test_that("PROC SQL checks types and tables under NOEXEC", {
  r <- sas_run(
    paste(
      "proc sql;",
      "  create table t (a num, b char(8));",
      "  insert into t values ('12.5', 'x');",
      "  insert into t values ('abc', 'y');",
      "  insert into t values (7, 'z');",
      "  update t set a = '3.25' where b = 'z';",
      "  select * from nosuch;",
      "  select * from t;",
      "quit;",
      sep = "\n"
    ),
    on_error = "sas"
  )
  m <- msgs(r)
  values <- "ERROR: Value 1 of VALUES clause 1 does not match the data type"
  expect_identical(sum(startsWith(m, values)), 2L)
  expect_true("ERROR: a, a numeric column, can only be updated with a numeric expression." %in% m)
  expect_true("ERROR: File WORK.NOSUCH.DATA does not exist." %in% m)
  expect_identical(sum(m == "NOTE: Statement not executed due to NOEXEC option."), 2L)
  expect_identical(
    sum(
      m == "NOTE: PROC SQL set option NOEXEC and will continue to check the syntax of statements."
    ),
    1L
  )
})

test_that('"<>" as MAX writes one NOTE per statement', {
  r <- sas_run("data _null_;\n  a = 1 <> 2; b = 3 <> 4 <> 5;\n  c = 1;\n  d = 2 <> 1;\nrun;")
  l <- echo_log(r)
  at <- which(l == 'NOTE: The "<>" operator is interpreted as "MAX".')
  expect_length(at, 3L)
  expect_identical(at[2], at[1] + 1L)
  expect_match(l[at[1] - 1L], "a = 1 <> 2; b = 3 <> 4 <> 5;", fixed = TRUE)
  expect_match(l[at[3] - 1L], "d = 2 <> 1;", fixed = TRUE)
})
