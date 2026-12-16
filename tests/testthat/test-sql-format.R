# The layout of the SQL text of a script (R/sql_format.R).

sql_lay_cases <- c(
  "  create table ds_eos as\n   select studyid,   usubjid,\n           max(case when dscat = 'DISPOSITION EVENT' and dsdecod = 'SCREEN FAILURE' then 1 else 0 end) as scrfl /* x */,\n max(dsstdt) as eosdt format=date9.\n    from ds where usubjid in (select usubjid from dm where armcd ne 'SCRNFAIL' and country = 'USA' and age > 18) group by studyid, usubjid order by usubjid;",
  "SELECT COUNT(*) INTO :n TRIMMED FROM ds_eos;",
  "/* lead */ create table j as select a.id, b.x from a left join b on a.id = b.id and a.k = b.k where a.v > 1 order by a.id;\ndelete from j where x is missing;",
  "create table u as select id from a union all corr select id from b;",
  "select \"it's\" as q, 'a''b' as r, '01jan2020'd as d from t;",
  "create table t (d num informat=date9. format=date9., c char(10) informat=$upcase., e num label='A long label');",
  "insert into t values (1, 'a', 10) values (2, 'a', 20) values (3, 'b', 30) values (4, 'b', 40);"
)

test_that("the laid-out SQL is the same statements, one clause per line, within the width", {
  for (s in sql_lay_cases) {
    out <- sql_layout(s)
    expect_true(sql_layout_same(s, out))
    lines <- strsplit(out, "\n", fixed = TRUE)[[1]]
    expect_true(all(nchar(lines) <= 80L))
    # laying out the layout changes nothing
    expect_identical(sql_layout(out), out)
  }
  out <- strsplit(sql_layout(sql_lay_cases[1]), "\n", fixed = TRUE)[[1]]
  expect_identical(out[1:4], c("create table ds_eos as", "select", "  studyid,", "  usubjid,"))
  expect_true("from ds" %in% out)
  expect_true("group by studyid, usubjid" %in% out)
  expect_true(any(grepl("as scrfl /* x */,", out, fixed = TRUE)))
  expect_true(any(out == "  select usubjid"))
})

test_that("keyword case, literals and comments are kept as written", {
  expect_identical(
    sql_layout(sql_lay_cases[2]),
    "SELECT COUNT(*)\nINTO :n TRIMMED\nFROM ds_eos;"
  )
  out <- sql_layout(sql_lay_cases[5])
  expect_match(out, "\"it's\" as q, 'a''b' as r, '01jan2020'd as d", fixed = TRUE)
  out <- sql_layout(sql_lay_cases[3])
  expect_match(out, "^/\\* lead \\*/\n")
  expect_match(out, "\nleft join b\n  on a.id = b.id and a.k = b.k\n", fixed = TRUE)
})

test_that("column lists and VALUES clauses break over lines", {
  out <- strsplit(sql_layout(sql_lay_cases[6]), "\n", fixed = TRUE)[[1]]
  expect_identical(out[1], "create table t (")
  expect_identical(out[length(out)], ");")
  out <- strsplit(sql_layout(sql_lay_cases[7]), "\n", fixed = TRUE)[[1]]
  expect_identical(out[1:2], c("insert into t", "values (1, 'a', 10)"))
})

test_that("text that is not SQL statements keeps its own layout", {
  expect_identical(sql_layout("select a from t"), "select a from t")
  expect_identical(sql_layout("select a from t; * a comment;"), "select a from t; * a comment;")
})
