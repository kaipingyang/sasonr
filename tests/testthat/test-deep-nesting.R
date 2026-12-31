# Long and deeply nested programs: the parser, the analysis and the code
# generators walk them without recursing once per level, so thousands of terms,
# parentheses or nested blocks do not exhaust R's evaluation stacks.

deep_code <- function(...) paste(c(...), collapse = "\n")

test_that("an expression of a thousand terms or hundreds of parentheses parses", {
  n <- 600L
  long <- sas_parse(deep_code(
    "data a;",
    paste0("  x = ", paste(rep("a", n), collapse = " + "), ";"),
    "run;"
  ))
  v <- long$steps[[1]]$stmts[[1]]$value
  expect_identical(v$node, "binary")
  expect_identical(v$rhs$name, "a")
  expect_identical(v$lhs$lhs$op, "+")

  m <- 600L
  right <- sas_parse(deep_code(
    "data a;",
    paste0("  x = ", strrep("(a - ", m), "b", strrep(")", m), ";"),
    "run;"
  ))
  v <- right$steps[[1]]$stmts[[1]]$value
  ok <- TRUE
  for (i in seq_len(m)) {
    ok <- ok && identical(v$op, "-") && identical(v$lhs$name, "a")
    v <- v$rhs
  }
  expect_true(ok)
  expect_identical(v$name, "b")

  left <- sas_parse(deep_code(
    "data a;",
    paste0("  x = ", strrep("(", m), "-a", strrep(" * 2)", m), ";"),
    "run;"
  ))
  v <- left$steps[[1]]$stmts[[1]]$value
  ok <- TRUE
  for (i in seq_len(m)) {
    ok <- ok && identical(v$op, "*")
    v <- v$lhs
  }
  expect_true(ok)
  expect_identical(v$node, "unary")
  expect_identical(v$arg$name, "a")
})

test_that("nested IF-THEN DO groups and SELECT groups parse", {
  n <- 600L
  ast <- sas_parse(deep_code(
    "data a;",
    rep("  if a > 0 then do; y = y + 1;", n),
    rep("  end;", n),
    "  select (y); when (1) select; otherwise z = 1; end; otherwise; end;",
    "run;"
  ))
  st <- ast$steps[[1]]$stmts
  expect_length(st, 2L)
  s <- st[[1]]
  ok <- TRUE
  for (i in seq_len(n)) {
    body <- s$then$body
    ok <- ok &&
      identical(s$stmt, "if") &&
      identical(s$then$stmt, "do") &&
      identical(body[[1]]$stmt, "assign") &&
      length(body) == if (i < n) 2L else 1L
    s <- body[[length(body)]]
  }
  expect_true(ok)
  sel <- st[[2]]
  expect_identical(sel$stmt, "select")
  expect_identical(sel$whens[[1]]$body$stmt, "select")
  expect_true(sel$whens[[1]]$body$has_otherwise)
  expect_true(sel$has_otherwise)
  expect_identical(sel$otherwise$stmt, "null")
})

# the recursive form of ast_problems() (before the explicit stack)
ast_problems_recursive <- function(x, path = "") {
  out <- character()
  if (inherits(x, "sas_node") || inherits(x, "sas_stmt")) {
    stmt <- inherits(x, "sas_stmt")
    kind <- if (stmt) x$stmt else x$node
    want <- if (stmt) paste0("sas_stmt_", kind) else paste0("sas_", kind)
    here <- paste0(path, if (stmt) " stmt " else " ", kind)
    if (!is.character(kind) || length(kind) != 1L) {
      return(paste0(path, ": a node without its kind"))
    }
    if (!identical(class(x), c(want, if (stmt) "sas_stmt" else "sas_node"))) {
      out <- c(out, paste0(here, ": class ", paste(class(x), collapse = "/")))
    }
    sp <- x$span
    if (
      !is.integer(sp) ||
        length(sp) != 6L ||
        !identical(names(sp), c("tok", "tok_end", "line", "col", "end_line", "end_col")) ||
        anyNA(sp) ||
        sp[["tok"]] > sp[["tok_end"]]
    ) {
      out <- c(out, paste0(here, ": span"))
    }
    req <- (if (stmt) ast_stmt_fields else ast_expr_fields)[[kind]]
    miss <- setdiff(req, names(x))
    if (length(miss)) {
      out <- c(out, paste0(here, ": no field ", paste(miss, collapse = ", ")))
    }
    path <- here
  }
  if (is.list(x)) {
    nm <- names(x) %||% rep("", length(x))
    for (k in seq_along(x)) {
      if (is.list(x[[k]])) {
        out <- c(
          out,
          ast_problems_recursive(x[[k]], paste0(path, "$", if (nzchar(nm[k])) nm[k] else k))
        )
      }
    }
  }
  out
}

test_that("ast_problems() reports what the recursive walk reported, in order", {
  a <- sas_parse(deep_code(
    "data out; set a;",
    "  if x in (1, 2) then y = sum(x, 2*z); else y = .;",
    "  do i = 1 to 3; select (i); when (1) z = -(i + 1); otherwise; end; end;",
    "run;"
  ))
  st <- a$steps[[1]]$stmts
  cases <- list(a, st[[2]], st[[3]])
  b <- st[[2]]
  b$cond$lhs <- NULL
  b$then$span <- NULL
  b$then$value$args[[2]]$node <- NULL
  cases <- c(cases, list(b))
  d <- st[[3]]
  class(d$body[[1]]$whens[[1]]$body$value) <- "sas_node"
  d$body[[1]]$whens[[1]]$body$value$arg$span[["tok"]] <- 10^6
  d$span <- NULL
  cases <- c(cases, list(d, list(b, list(d, 1))))
  for (x in cases) {
    expect_identical(ast_problems(x, "top"), ast_problems_recursive(x, "top"))
  }
  expect_length(ast_problems(d), 3L)
})

test_that("long chains of operations run as folds with the results and log of nested calls", {
  withr::local_options(sasonr.step_notes = TRUE)
  P <- deep_code
  v <- function(k) c("a", "b", "c", "1", "2.5")[(k %% 5) + 1]
  chain <- function(n, ops) {
    paste0(v(1), paste0(" ", rep_len(ops, n), " ", vapply(seq_len(n) + 1L, v, ""), collapse = ""))
  }
  rchain <- function(n, ops) {
    ops <- rep_len(ops, n)
    s <- v(n + 1L)
    for (k in rev(seq_len(n))) {
      s <- paste0("(", v(k), " ", ops[k], " ", s, ")")
    }
    s
  }
  i <- data.frame(a = c(1, NA, 3, 4), b = c(2, 3, NA, 1), c = c(0, 1, 2, 3))
  # a vectorised step (L1) and a row-wise step (L3)
  progs <- c(
    P(
      "data o; set i;",
      paste0("  x = ", chain(70, c("+", "-")), ";"),
      paste0("  y = ", rchain(70, c("+", "-", "*")), ";"),
      # (MAX below the top of an assignment can stop its arithmetic: nested calls)
      paste0("  z = ", rchain(70, c("+", "-", "max")), ";"),
      "run;"
    ),
    P(
      "data o; set i;",
      "  retain r 0;",
      paste0("  r = r + ", chain(70, "+"), ";"),
      "  if mod(_n_, 2) then output;",
      "run;"
    )
  )
  run <- function(code) {
    r <- sas_run(code, work = list(i = i))
    list(o = as.data.frame(r$work$o), log = format(r$log))
  }
  folded <- lapply(progs, run)
  scripts <- vapply(
    progs,
    function(p) paste(format(sas_script(sas_translate(p, work = list(i = i)))), collapse = "\n"),
    ""
  )
  expect_match(scripts[1], "sas_rt_lfold(", fixed = TRUE)
  expect_match(scripts[1], "sas_rt_rfold(", fixed = TRUE)
  expect_match(scripts[2], "level L3", fixed = TRUE)
  expect_match(scripts[2], "sas_rt_lfold(", fixed = TRUE)
  local_mocked_bindings(gen_chain_min = .Machine$integer.max)
  nested <- lapply(progs, run)
  expect_identical(folded, nested)
  expect_true(any(grepl("Missing values were generated", folded[[1]]$log)))
})

test_that("an expression of hundreds of nested parentheses translates and runs", {
  withr::local_options(sasonr.step_notes = TRUE)
  n <- 600L
  r <- sas_run(deep_code(
    "data a;",
    "  a = 1; b = .;",
    paste0("  y = ", strrep("(a + ", n), "b", strrep(")", n), ";"),
    "run;"
  ))
  expect_identical(r$work$a$y, NA_real_)
  expect_true(any(grepl("Missing values were generated", format(r$log))))
})

test_that("deeply nested IF, DO and SELECT blocks translate and run", {
  n <- 260L
  r <- sas_run(deep_code(
    "data a;",
    "  a = 1; y = 0; z = 0;",
    rep("  if a > 0 then do; y = y + 1;", n),
    rep("  select (a); when (1) do; z = z + 1;", 20L),
    rep("  end; otherwise; end;", 20L),
    rep("  end;", n),
    "run;"
  ))
  expect_identical(r$work$a$y, as.numeric(n))
  expect_identical(r$work$a$z, 20)
})

test_that("nesting deeper than the walks support fails loud", {
  # a prefix minus 300 times: the generated calls nest 300 deep, past the
  # parser limit of the generated expression (the same error as 2000 deep,
  # which the performance tier keeps)
  code <- deep_code("data a;", "  x = 1;", paste0("  nn = ", strrep("- ", 300L), "x;"), "run;")
  expect_error(sas_run(code), "nesting deeper", class = "sasonr_unsupported")
})

test_that("nesting 2000 deep fails loud", {
  skip_if_not_perf()
  # a prefix minus 2000 times: the generated calls nest 2000 deep
  code <- deep_code("data a;", "  x = 1;", paste0("  nn = ", strrep("- ", 2000L), "x;"), "run;")
  # (translation now walks such chains without recursion; running the
  # generated calls still needs R's evaluation stack)
  expect_error(sas_run(code), "nesting deeper", class = "sasonr_unsupported")
})
