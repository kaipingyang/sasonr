# SAS functions written as DuckDB expressions (sql_duck_call(),
# sql_duck_fns2()): the values of fixed expressions over a one-row table,
# compared exactly (numbers as HEX16 text, the missing value by its
# rank), and the rows that fail loud (`bad`).

fns_hex <- function(x) toupper(paste(rev(as.character(writeBin(x, raw()))), collapse = ""))

# The value of SQL expression `expr` with the columns of `cols` (a named list
# of one value each: a number, a special missing value or a text) as list(v,
# m, s, bad), or "uncovered".
fns_eval <- function(expr, cols = list()) {
  e <- sas_parse(paste0("proc sql; select ", expr, " as r from t; quit;"))$steps[[
    2
  ]]$stmt$query$items[[1]]$expr
  df <- list(r0 = 1L)
  refs <- list()
  for (k in seq_along(cols)) {
    v <- cols[[k]]
    cn <- paste0("c", k)
    if (is.character(v)) {
      s <- sub(" +$", "", v)
      df[[cn]] <- s
      raw <- if (identical(s, v) && nzchar(s)) {
        cn
      } else {
        sprintf("rpad(%s, %d, ' ')", cn, max(1L, nchar(v)))
      }
      refs[[names(cols)[k]]] <- sql_duck_ref_chr(
        cn,
        raw = raw,
        pad_len = max(1L, nchar(v)),
        min_len = nchar(v)
      )
    } else {
      mi <- sas_miss_code(v)
      df[[cn]] <- if (is.na(v)) 0 else v
      df[[paste0("m", k)]] <- mi
      refs[[names(cols)[k]]] <- sql_duck_ref_num(
        cn,
        if (!is.na(mi)) paste0("m", k),
        sql_duck_bounds(v)
      )
    }
  }
  cx <- new.env(parent = emptyenv())
  cx$ref <- function(x) refs[[x$name]]
  cx$items <- list()
  cx$calc <- character()
  cx$params <- list()
  cx$pidx <- new.env(parent = emptyenv())
  cx$rcol_list <- list()
  cx$proj <- TRUE
  cx$single_table <- TRUE
  cx$yearcutoff <- 1940L
  cx$dropped <- FALSE
  cx$depth <- 0L
  cx$in_item <- TRUE
  x <- tryCatch(sql_duck_x(e, cx), sql_duck_uncovered = function(c) NULL)
  if (is.null(x)) {
    return("uncovered")
  }
  if (x$t == "bool") {
    x <- sql_duck_num(x)
  }
  sel <- if (x$t == "chr") {
    sprintf("%s AS s", x$s)
  } else {
    c(
      sprintf("(%s)::DOUBLE AS v", x$v),
      if (!is.null(x$mc)) sprintf("(CASE WHEN %s THEN %s END) AS m", x$mc, x$m)
    )
  }
  sel <- c(sel, sprintf("coalesce(%s, FALSE) AS b", x$bad %||% "FALSE"))
  q <- sprintf("SELECT %s FROM t", paste(sel, collapse = ", "))
  p <- cx$params
  if (length(p)) {
    rn <- sql_duck_renumber(q, p)
    q <- rn$sql
    p <- rn$params
  }
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  duckdb::duckdb_register(con, "t", as.data.frame(df, stringsAsFactors = FALSE))
  r <- DBI::dbGetQuery(con, q, params = if (length(p)) unname(p))
  if (x$t == "chr") {
    return(list(s = r$s, bad = r$b))
  }
  m <- if (!is.null(r$m)) r$m else NA
  list(v = if (is.na(m)) fns_hex(r$v) else NA, m = m, bad = r$b)
}

# `expr` gives number `hex` (or the missing value of rank `m`) without
# failing loud, both written as it is and with its constants as columns
expect_fn_num <- function(expr, hex = NA, m = NA, cols = list()) {
  r <- fns_eval(expr, cols)
  expect_true(is.list(r), info = expr)
  expect_identical(r$bad, FALSE, info = expr)
  expect_identical(r$v, hex, info = expr)
  expect_identical(as.integer(r$m), as.integer(m), info = expr)
}

expect_fn_chr <- function(expr, s, cols = list()) {
  r <- fns_eval(expr, cols)
  expect_true(is.list(r), info = expr)
  expect_identical(r$bad, FALSE, info = expr)
  expect_identical(r$s, s, info = expr)
}

expect_fn_bad <- function(expr, cols = list()) {
  r <- fns_eval(expr, cols)
  expect_true(is.list(r), info = expr)
  expect_identical(r$bad, TRUE, info = expr)
}

test_that("INT, FLOOR and CEIL have the SAS fuzz and signed zeros", {
  skip_if_not_installed("duckdb")
  expect_fn_num("int(x)", "4008000000000000", cols = list(x = 3 - 1e-13))
  expect_fn_num("int(x)", "C008000000000000", cols = list(x = -3 + 1e-13))
  expect_fn_num("int(x)", "8000000000000000", cols = list(x = 0))
  expect_fn_num("int(x)", "430C6BF526340000", cols = list(x = 1e15 + 0.5))
  expect_fn_num("int(x)", "0000000000000000", cols = list(x = 1e-300))
  expect_fn_num("int(x)", m = 1L, cols = list(x = sas_missing(".A")))
  expect_fn_num("floor(x)", "0000000000000000", cols = list(x = -0))
  expect_fn_num("ceil(x)", "8000000000000000", cols = list(x = -0.5))
  expect_fn_num("floor(-2.1)", "C008000000000000")
})

test_that("the unary minus of a missing value is `.` without failing", {
  skip_if_not_installed("duckdb")
  expect_fn_num("-x", m = 1L, cols = list(x = sas_missing(".A")))
})

test_that("ROUND with a constant unit", {
  skip_if_not_installed("duckdb")
  expect_fn_num("round(x, 0.1)", "4004000000000000", cols = list(x = 2.45))
  expect_fn_num("round(x, 0.01)", "3FF028F5C28F5C29", cols = list(x = 1.005))
  expect_fn_num("round(x, 2.5)", "401E000000000000", cols = list(x = 7.5))
  expect_fn_num("round(x, 0.001)", "3FD54FDF3B645A1D", cols = list(x = 1 / 3))
  expect_fn_num("round(x)", "C008000000000000", cols = list(x = -2.5))
  expect_fn_num("round(x)", "8000000000000000", cols = list(x = -0.4))
  expect_fn_num("round(x, 1e-300)", "7E37E43C8800759C", cols = list(x = 1e300))
  expect_fn_num("round(x, 0.1)", m = 1L, cols = list(x = sas_missing("._")))
  expect_fn_num("round(5.5, .)", m = 1L)
  expect_fn_bad("round(x, 0)", cols = list(x = 5))
  expect_fn_bad("round(x, -1)", cols = list(x = 5.5))
  expect_identical(fns_eval("round(x, u)", list(x = 1, u = 0.1)), "uncovered")
})

test_that("CONSTANT gives its value", {
  skip_if_not_installed("duckdb")
  expect_fn_num("constant('PI')", "400921FB54442D18")
  expect_fn_num("constant('EXACTINT', .)", "4340000000000000")
})

test_that("character functions", {
  skip_if_not_installed("duckdb")
  expect_fn_chr("compbl(x)", " a b", cols = list(x = "  a  b"))
  expect_fn_chr("compress(x)", "abc", cols = list(x = "a b c"))
  expect_fn_chr("compress(name, 'aeiou')", "Alfrd", cols = list(name = "Alfred"))
  expect_fn_chr("compress('a1 b2', '', 'd')", "ab")
  expect_fn_chr("compress(x, '12', 'k')", "12", cols = list(x = "a1b2"))
  expect_fn_chr("right(x)", "  abc", cols = list(x = "abc  "))
  expect_fn_chr("repeat(x, 2)", "ababab", cols = list(x = "ab"))
  expect_fn_chr("repeat(x, n)", "", cols = list(x = "ab", n = -1))
  expect_fn_chr("byte(x)", "A", cols = list(x = 65))
  expect_fn_bad("byte(x)", cols = list(x = -1))
  expect_fn_chr("tranwrd(x, 'an', 'AN')", "bANANa", cols = list(x = "banana"))
  expect_fn_chr("substrn(x, 0, 3)", "ab", cols = list(x = "abcdef"))
  expect_fn_chr("substrn(x, p, 3)", "", cols = list(x = "abcdef", p = NA_real_))
  expect_fn_bad("substrn(x, p, 3)", cols = list(x = "abcdef", p = -1e300))
  expect_fn_chr("cat(x, ' b ', 'c ')", "a b c", cols = list(x = "a"))
  expect_fn_chr("scan(x, 2)", "b", cols = list(x = "a b c"))
  expect_fn_chr("scan(x, -1)", "c", cols = list(x = "a b c"))
  expect_fn_chr("scan(x, n)", "", cols = list(x = "a b c", n = 0))
  expect_fn_chr("scan(x, 3, ',', 'm')", "", cols = list(x = "a,b,,c"))
  expect_fn_bad("scan(x, n)", cols = list(x = "a b c", n = 2^31))
})

test_that("numbers from character values", {
  skip_if_not_installed("duckdb")
  # (LENGTHC is not listed for PROC SQL in the registry: its form alone)
  local({
    local_mocked_bindings(sql_duck_fn_allowed = function(name) TRUE)
    expect_fn_num("lengthc(x)", "4014000000000000", cols = list(x = "abc  "))
  })
  expect_fn_num("find(x, 'bc')", "4000000000000000", cols = list(x = "abcabc"))
  expect_fn_num("find(x, 'BC', 'i')", "4000000000000000", cols = list(x = "abcabc"))
  expect_fn_num("find(x, 'bc', 3)", "4014000000000000", cols = list(x = "abcabc"))
  expect_fn_num("indexc(x, 'fd')", "4010000000000000", cols = list(x = "abcdef"))
  expect_fn_num("cmiss(x, y, 'a', '')", "4000000000000000", cols = list(x = 1, y = NA_real_))
  expect_fn_num("countw(x)", "4008000000000000", cols = list(x = "a b  c"))
  expect_fn_num("countw(x, ',', 'm')", "4010000000000000", cols = list(x = "a,b,,c"))
  expect_fn_num("count(x, 'an')", "4000000000000000", cols = list(x = "banana"))
  expect_fn_num("rank(x)", "4050400000000000", cols = list(x = "A"))
})

test_that("dates after the year 4000, DATEPART of -0 and BAND", {
  skip_if_not_installed("duckdb")
  expect_fn_num("day(x)", "4000000000000000", cols = list(x = 2936549))
  expect_fn_num("day(x)", "403F000000000000", cols = list(x = 6589335))
  expect_fn_num("datepart(x)", "0000000000000000", cols = list(x = -0))
  expect_fn_num("band(x, 1)", "3FF0000000000000", cols = list(x = 1.5))
  expect_fn_bad("band(x, 1)", cols = list(x = NA_real_))
})

test_that("TIMEPART of -0 is +0", {
  skip_if_not_installed("duckdb")
  expect_fn_num("timepart(x)", "0000000000000000", cols = list(x = -0))
})
