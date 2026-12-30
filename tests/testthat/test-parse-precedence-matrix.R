# Exhaustive parse-tree coverage of the DATA step operator table.
# Documented source: SAS 9.4, Order of Operation in Compound Expressions
# (Table 9.7).  Group 1 binds right to left; the other groups bind left to
# right.  The DATA step IN condition binds tighter than the comparison chain
# (operators.R of sasonr.lang), and colon spellings are the same operators with a colon.

px <- function(code) expr_to_sexpr(sas_parse_expr(code))

expect_trees <- function(exprs, expected) {
  got <- vapply(exprs, px, "")
  bad <- which(got != expected)
  if (length(bad)) {
    i <- bad[[1L]]
    expect_identical(
      got[[i]],
      expected[[i]],
      info = sprintf("%s (first of %d mismatches)", exprs[[i]], length(bad))
    )
  } else {
    testthat::succeed()
  }
}

alias <- c(
  eq = "=",
  ne = "^=",
  lt = "<",
  le = "<=",
  gt = ">",
  ge = ">=",
  "&" = "and",
  "|" = "or",
  "!" = "or",
  "><" = "min",
  "<>" = "max",
  "!!" = "||"
)
node <- function(op) {
  colon <- endsWith(op, ":")
  base <- if (colon) substr(op, 1L, nchar(op) - 1L) else op
  if (base %in% names(alias)) {
    base <- alias[[base]]
  }
  paste0(base, if (colon) ":" else "")
}
in_ops <- c("in", "not in")
is_in <- function(op) op %in% in_ops
in_node <- function(op) if (identical(op, "in")) "in" else "not-in"
level <- function(op) {
  if (op %in% c("or", "|", "!")) {
    return(1L)
  }
  if (op %in% c("and", "&")) {
    return(2L)
  }
  if (is_in(op)) {
    return(4L)
  }
  if (op %in% c("||", "!!")) {
    return(5L)
  }
  if (op %in% c("+", "-")) {
    return(6L)
  }
  if (op %in% c("*", "/")) {
    return(7L)
  }
  if (op %in% c("**", "min", "max", "><", "<>")) {
    return(8L)
  }
  3L
}
is_cmp <- function(op) !is_in(op) && level(op) == 3L

cmp_ops <- c(
  "=",
  "^=",
  "<",
  "<=",
  ">",
  ">=",
  "=:",
  "^=:",
  "<:",
  "<=:",
  ">:",
  ">=:",
  "eq",
  "ne",
  "lt",
  "le",
  "gt",
  "ge",
  "eq:",
  "ne:",
  "lt:",
  "le:",
  "gt:",
  "ge:"
)
other_ops <- c(
  "**",
  "min",
  "max",
  "><",
  "<>",
  "*",
  "/",
  "+",
  "-",
  "||",
  "!!",
  "and",
  "&",
  "or",
  "|",
  "!"
)
plain_ops <- c(cmp_ops, other_ops)

test_that("every plain operator pair follows the table", {
  exprs <- character(length(plain_ops)^2L)
  expected <- character(length(plain_ops)^2L)
  k <- 0L
  for (op1 in plain_ops) {
    for (op2 in plain_ops) {
      if (is_cmp(op1) && is_cmp(op2)) {
        next
      }
      k <- k + 1L
      expr <- paste("a", op1, "b", op2, "c")
      exprs[[k]] <- expr
      l1 <- level(op1)
      l2 <- level(op2)
      n1 <- node(op1)
      n2 <- node(op2)
      expected[[k]] <- if (l1 > l2) {
        sprintf("(%s (%s a b) c)", n2, n1)
      } else if (l1 < l2) {
        sprintf("(%s a (%s b c))", n1, n2)
      } else if (l1 == 8L) {
        sprintf("(%s a (%s b c))", n1, n2)
      } else {
        sprintf("(%s (%s a b) c)", n2, n1)
      }
    }
  }
  expect_trees(exprs[seq_len(k)], expected[seq_len(k)])
})

test_that("every comparison operator pair is a chain", {
  exprs <- character(length(cmp_ops)^2L)
  expected <- character(length(cmp_ops)^2L)
  k <- 0L
  for (op1 in cmp_ops) {
    for (op2 in cmp_ops) {
      k <- k + 1L
      exprs[[k]] <- paste("a", op1, "b", op2, "c")
      expected[[k]] <- sprintf("(chain %s %s a b c)", node(op1), node(op2))
    }
  }
  expect_trees(exprs[seq_len(k)], expected[seq_len(k)])
  expect_identical(px("a < b = c >= d"), "(chain < = >= a b c d)")
  expect_error(sas_parse_expr("a =: b = c < d"), class = "sasonr_unsupported")
})

test_that("IN conditions pair with every operator", {
  all_ops <- c(plain_ops, in_ops)
  n <- length(all_ops)^2L
  exprs <- character(n)
  expected <- character(n)
  error_exprs <- character(n)
  k <- 0L
  ke <- 0L
  for (op1 in all_ops) {
    for (op2 in all_ops) {
      if (!is_in(op1) && !is_in(op2)) {
        next
      }
      if (is_in(op1)) {
        expr <- if (is_in(op2)) {
          paste("a", op1, "(1, 2)", op2, "(3, 4)")
        } else {
          paste("a", op1, "(1, 2)", op2, "c")
        }
        if (!is_in(op2) && level(op2) > 4L) {
          ke <- ke + 1L
          error_exprs[[ke]] <- expr
          next
        }
        n2 <- if (is_in(op2)) in_node(op2) else node(op2)
        k <- k + 1L
        exprs[[k]] <- expr
        expected[[k]] <- sprintf(
          "(%s (%s a 1 2) %s)",
          n2,
          in_node(op1),
          if (is_in(op2)) "3 4" else "c"
        )
        next
      }
      k <- k + 1L
      exprs[[k]] <- paste("a", op1, "b", op2, "(1, 2)")
      expected[[k]] <- if (level(op1) > 4L) {
        sprintf("(%s (%s a b) 1 2)", in_node(op2), node(op1))
      } else {
        sprintf("(%s a (%s b 1 2))", node(op1), in_node(op2))
      }
    }
  }
  expect_trees(exprs[seq_len(k)], expected[seq_len(k)])
  for (expr in error_exprs[seq_len(ke)]) {
    expect_error(sas_parse_expr(expr), class = "sasonr_syntax_error", info = expr)
  }
})

test_that("unary prefixes pair with every operator", {
  prefix_node <- c("+" = "+", "-" = "neg", "not" = "not", "^" = "not", "~" = "not")
  pref <- names(prefix_node)
  n <- length(pref) * (length(plain_ops) * 2L + length(in_ops)) + length(pref)^2L
  exprs <- character(n)
  expected <- character(n)
  k <- 0L
  for (p in pref) {
    for (op in plain_ops) {
      k <- k + 1L
      expr1 <- paste(p, "a", op, "b")
      exprs[[k]] <- expr1
      expected[[k]] <- if (level(op) == 8L) {
        sprintf("(%s (%s a b))", prefix_node[[p]], node(op))
      } else {
        sprintf("(%s (%s a) b)", node(op), prefix_node[[p]])
      }
      k <- k + 1L
      exprs[[k]] <- paste("a", op, p, "b")
      expected[[k]] <- sprintf("(%s a (%s b))", node(op), prefix_node[[p]])
    }
    for (op in in_ops) {
      k <- k + 1L
      exprs[[k]] <- paste(p, "a", op, "(1, 2)")
      expected[[k]] <- sprintf("(%s (%s a) 1 2)", in_node(op), prefix_node[[p]])
    }
  }
  for (p1 in pref) {
    for (p2 in pref) {
      k <- k + 1L
      exprs[[k]] <- paste(p1, p2, "a")
      expected[[k]] <- sprintf("(%s (%s a))", prefix_node[[p1]], prefix_node[[p2]])
    }
  }
  expect_trees(exprs[seq_len(k)], expected[seq_len(k)])
})

test_that("Group 1 operators associate to the right", {
  group1 <- c("**", "min", "max", "><", "<>")
  exprs <- character(length(group1)^2L)
  expected <- character(length(group1)^2L)
  k <- 0L
  for (op1 in group1) {
    for (op2 in group1) {
      k <- k + 1L
      exprs[[k]] <- paste("a", op1, "b", op2, "c")
      expected[[k]] <- sprintf("(%s a (%s b c))", node(op1), node(op2))
    }
  }
  expect_trees(exprs[seq_len(k)], expected[seq_len(k)])
  expect_identical(px("a ** b ** c ** d"), "(** a (** b (** c d)))")
  expect_identical(px("a min b max c ** d"), "(min a (max b (** c d)))")
})

test_that("the colon IN forms use =: with the table groups", {
  expect_identical(px("x in: (1)"), "(=: x 1)")
  expect_identical(px("x in: (1, 2)"), "(or (=: x 1) (=: x 2))")
  expect_identical(px("x not in: (1)"), "(not (=: x 1))")
  expect_identical(px("x not in: (1, 2)"), "(not (or (=: x 1) (=: x 2)))")
  expect_identical(px("x < y in: (1, 2)"), "(< x (or (=: y 1) (=: y 2)))")
  expect_identical(px("x in: (1, 2) < y"), "(< (or (=: x 1) (=: x 2)) y)")
  expect_identical(px("x in: (1, 2) and y"), "(and (or (=: x 1) (=: x 2)) y)")
  expect_identical(px("x and y in: (1, 2)"), "(and x (or (=: y 1) (=: y 2)))")
  expect_error(sas_parse_expr("x in: (1, 2) + y"), class = "sasonr_syntax_error")
  expect_error(sas_parse_expr("x + y in: (1, 2)"), class = "sasonr_unsupported")
})
