# Code paths that once grew quadratically with the size of a step (thousands of
# DATALINES lines or statements, hundreds of thousands of OUTPUTs) give the
# same results as the element-by-element forms they replaced.

# the element-by-element form of cg_normalize() (before the call was rebuilt
# from a list)
cg_normalize_elementwise <- function(e) {
  if (inherits(e, "cg_pipe")) {
    e$src <- cg_normalize_elementwise(e$src)
    e$stages <- lapply(e$stages, cg_normalize_elementwise)
    return(e)
  }
  if (!is.call(e)) {
    return(e)
  }
  for (k in seq_along(e)[-1]) {
    if (!is.null(e[[k]]) && !identical(e[[k]], quote(expr = ))) {
      e[[k]] <- cg_normalize_elementwise(e[[k]])
    }
  }
  if (identical(e[[1]], as.name("{")) && length(e) > 2L) {
    for (k in 2:(length(e) - 1L)) {
      s <- e[[k]]
      if (
        is.call(s) &&
          identical(s[[1]], as.name("if")) &&
          length(s) == 3L &&
          !(is.call(s[[3]]) && identical(s[[3]][[1]], as.name("{")))
      ) {
        s[[3]] <- call("{", s[[3]])
        e[[k]] <- s
      }
    }
  }
  e
}

test_that("cg_normalize() gives the element-by-element result", {
  # fmt: skip
  cases <- list(
    quote(x),
    quote(f(a = 1, , NULL, g(h(2)), b = "s")),
    quote(x[, 1]),
    quote({
      if (a) b <- 1
      if (c) d(if (e) f)
      g <- function(x, y = 2) {
        if (x) y
        x
      }
      if (h) i
    }),
    quote(f(a, {
      if (p) q
      r
    })),
    rlang::call2("c", !!!as.list(as.character(seq_len(3000)))),
    rlang::call2("{", !!!rep(list(quote(if (a) b <- 1)), 500), quote(z)),
    cg_pipe(quote(df), list(quote(mutate(x = 1)), quote(filter({
      if (a) b
      c
    }))), target = "out")
  )
  for (e in cases) {
    expect_identical(cg_normalize(e), cg_normalize_elementwise(e))
  }
})

test_that("many DATALINES lines are read in order, with the step's line numbers", {
  n <- 500L
  vals <- (seq_len(n) * 7919L) %% 10007L
  code <- paste(
    c(
      "data a;",
      "  input x @@;",
      "  datalines;",
      as.character(vals),
      ";",
      "run;",
      "data _null_; set a end = e; s + x; z = 1 / 0; if e then put s= _n_=; run;"
    ),
    collapse = "\n"
  )
  withr::local_options(sasonr.step_notes = TRUE)
  res <- sas_run(code)
  lg <- as.character(sas_log(res))
  expect_identical(res$work$a$x, as.numeric(vals))
  expect_true(any(grepl(paste0("s=", sum(vals), " _N_=", n), lg, fixed = TRUE)))
  # the program lines after the data lines keep their numbers
  expect_true(any(startsWith(lg, paste0(n + 4L, " "))))
  expect_true(any(grepl(paste0("detected at line ", n + 6L, " column"), lg, fixed = TRUE)))
})

test_that("a row-by-row step writes many OUTPUT observations in order", {
  code <- "data b; do i = 1 to 5000; x = mod(i * 7, 13); output; end; run;"
  res <- sas_run(code)
  expect_identical(nrow(res$work$b), 5000L)
  expect_identical(res$work$b$i, as.numeric(1:5000))
  expect_identical(res$work$b$x, as.numeric((1:5000 * 7) %% 13))
})

test_that("sas_rt_write_pdv() appends to every output data set", {
  st <- sas_rt_step_state(list(a = 1, b = 2), outputs = list(c("a", "b"), "b"))
  for (i in 1:3) {
    sas_rt_write_pdv(st, list(a = i, b = 10 * i))
  }
  sas_rt_write_pdv(st, list(a = 4, b = 40), k = 2L)
  expect_identical(sas_rt_step_output(st, 1L), tibble::tibble(a = c(1, 2, 3), b = c(10, 20, 30)))
  expect_identical(sas_rt_step_output(st, 2L), tibble::tibble(b = c(10, 20, 30, 40)))
})

test_that("the output buffers grow by doubling, with the compiled writer", {
  st <- sas_rt_step_state(list(a = 1, s = "  "), outputs = list(c("a", "s")))
  pdv <- st$pdv
  n <- 3000L
  for (i in seq_len(n)) {
    pdv$a <- i / 2
    pdv$s <- if (i %% 2) "ab" else "cd"
    sas_rt_write_pdv(st, pdv)
  }
  expect_false(is.null(st$bufs[[1]]$fast))
  out <- sas_rt_step_output(st, 1L)
  expect_identical(out$a, seq_len(n) / 2)
  expect_identical(out$s, rep(c("ab", "cd"), length.out = n))
  # a numeric value written to a character variable fails loud
  pdv$s <- 1
  expect_error(sas_rt_write_pdv(st, pdv), class = "sasonr_runtime_error")
})

test_that("both writers keep the type of each variable, as the slow path does", {
  # a logical prototype (NA): the slow writer (few rows) and the compiled one
  # (many rows) write the same column; a value of a higher type fails loud
  for (n in c(10L, 3000L)) {
    st <- sas_rt_step_state(list(a = NA, x = 0), outputs = list(c("a", "x")))
    pdv <- st$pdv
    for (i in seq_len(n)) {
      pdv$x <- i
      sas_rt_write_pdv(st, pdv)
    }
    expect_identical(is.null(st$bufs[[1]]$fast), n < 2048L)
    out <- sas_rt_step_output(st, 1L)
    expect_identical(out$a, rep(NA, n))
    expect_identical(out$x, as.numeric(seq_len(n)))
    pdv$a <- 1.5
    sas_rt_write_pdv(st, pdv)
    expect_error(sas_rt_step_output(st, 1L), class = "sasonr_runtime_error")
  }
})

test_that("the output buffers start with the rows of the driving readers only for the implicit OUTPUT", {
  df <- tibble::tibble(a = as.numeric(1:5000))
  r <- sas_rt_set_reader(df)
  st <- sas_rt_step_state(
    list(a = NA_real_),
    outputs = list("a"),
    readers = list(r),
    drive = list(r),
    implicit = TRUE
  )
  expect_identical(st$bufs[[1]]$cap, 5064L)
  expect_true(st$compile)
  st <- sas_rt_step_state(
    list(a = NA_real_),
    outputs = list("a"),
    readers = list(r),
    drive = list(r)
  )
  expect_identical(st$bufs[[1]]$cap, 64L)
  # a reader that does not drive the iterations (POINT=, if 0 then set)
  st <- sas_rt_step_state(
    list(a = NA_real_),
    outputs = list("a"),
    readers = list(r),
    implicit = TRUE
  )
  expect_identical(st$bufs[[1]]$cap, 64L)
  expect_false(st$compile)
  x <- sas_translate(
    "data b; if 0 then set a; set c point = k; k = 1; output; stop; run;",
    work = list(a = df, c = df)
  )
  code <- paste(x$steps[[1]]$code, collapse = "\n")
  expect_false(grepl("drive =", code, fixed = TRUE))
  x <- sas_translate("data b; set a; if a > 2; run;", work = list(a = df), level = "L3")
  code <- paste(x$steps[[1]]$code, collapse = "\n")
  expect_match(code, "drive = list(.r)", fixed = TRUE)
  expect_match(code, "implicit = TRUE", fixed = TRUE)
})

test_that("a script of an earlier version stops with a clear message", {
  expect_error(sas_rt_iter_run(quote(x)), "earlier sasonr version", class = "sasonr_old_script")
  st <- sas_rt_step_state(list(a = 1))
  expect_error(sas_rt_iter_begin(st, list(a = 1)), "write it again with sas_script")
})

test_that("a reader copies observations into the PDV by position", {
  df <- tibble::tibble(a = as.numeric(1:3000), c = rep(c("x", "y"), 1500))
  for (d in list(df[1:5, ], df)) {
    r <- sas_rt_set_reader(d)
    st <- sas_rt_step_state(
      list(a = NA_real_, c = " "),
      outputs = list(c("a", "c")),
      readers = list(r)
    )
    pdv <- st$pdv
    for (i in seq_len(nrow(d))) {
      sas_rt_set_next(r, pdv)
      sas_rt_write_pdv(st, pdv)
    }
    expect_identical(sas_rt_step_output(st, 1L), d)
  }
})

test_that("a step of many statements is classified as before", {
  rows <- vapply(seq_len(300), function(i) sprintf("x = %d; output;", i), "")
  code <- paste(c("data c;", rows, "put 'done';", "run;"), collapse = "\n")
  res <- sas_run(code)
  expect_identical(res$work$c$x, as.numeric(seq_len(300)))
})

test_that("stats_seq_sum() gives the bits of the recursive filter", {
  ref <- function(x) as.numeric(stats::filter(x, 1, method = "recursive"))[length(x)]
  bits <- function(v) writeBin(as.double(v), raw())
  set.seed(20261201)
  cases <- list(
    c(-0, -0),
    c(-0, 0),
    c(0.1, 0.2, 0.3),
    c(1e16, 1, -1e16, 1),
    c(Inf, 1),
    c(Inf, -Inf, 1),
    c(Inf, -Inf),
    c(1, NA, 2),
    c(NaN, 1),
    1:10,
    c(TRUE, FALSE, TRUE),
    runif(200) * 10^sample(-20:20, 200, TRUE),
    rnorm(256) * 1e8,
    rnorm(257),
    rnorm(5000)
  )
  for (x in cases) {
    expect_identical(bits(stats_seq_sum(x)), bits(ref(x)))
  }
})

test_that("a step of many HEX16. reads builds no condition object", {
  # each block reads HEX16. values: a condition built on every call (even
  # with no failing row) captured the backtrace of the nested pipeline, so a
  # step of n blocks took time n^2
  blk <- paste0(
    "id = '%d'; x = input('430C6BF526340000', hex16.); ",
    "u = input('3FE0000000000000', hex16.); output;"
  )
  step <- function(n) {
    paste(
      c("data p;", "length id $8;", sprintf(blk, seq_len(n)), "run;"),
      collapse = "\n"
    )
  }
  local_mocked_bindings(unsupported_cond = function(msg) stop("condition built"))
  res <- sas_run(step(10L))
  expect_identical(res$work$p$id, as.character(1:10))
  expect_identical(res$work$p$u, rep(0.5, 10))
})

test_that("a step's run time grows linearly with its OUTPUT statements", {
  skip_if_not_perf()
  # each block reads HEX16. values: a condition built on every call (even
  # with no failing row) captured the backtrace of the nested pipeline, so a
  # step of n blocks took time n^2
  blk <- paste0(
    "id = '%d'; x = input('430C6BF526340000', hex16.); ",
    "u = input('3FE0000000000000', hex16.); output;"
  )
  step <- function(n) {
    paste(
      c("data p;", "length id $8;", sprintf(blk, seq_len(n)), "run;"),
      collapse = "\n"
    )
  }
  local_mocked_bindings(unsupported_cond = function(msg) stop("condition built"))
  res <- sas_run(step(10L))
  expect_identical(res$work$p$id, as.character(1:10))
  expect_identical(res$work$p$u, rep(0.5, 10))
  # The mocked unsupported_cond() above is the gate for HEX16. reads (a
  # condition built per call fails the test). The timing below is a cheap
  # guard for other super-linear paths: linear gives a ratio of about 4,
  # quadratic about 16; the faster of two runs damps a loaded machine. Valid
  # HEX16 values never reach the mock. (Larger measurements are development
  # benchmarks, archived, not rerun.)
  t10 <- min(replicate(2, system.time(sas_run(step(10L)))[["elapsed"]]))
  t40 <- min(replicate(2, system.time(sas_run(step(40L)))[["elapsed"]]))
  expect_lt(t40 / max(t10, 0.05), 10)
})

test_that("sas_script() time grows linearly with the statements of a step", {
  skip_if_not_perf()
  # the text of each item of a step is laid out once, when the translation
  # leaves the engine; a layout on every read of the items made the script of
  # a step of n statements take time n^2
  step <- function(n) {
    paste(
      c("data _null_;", sprintf("call symputx('m%d', %d);", seq_len(n), seq_len(n)), "run;"),
      collapse = "\n"
    )
  }
  render <- function(n) {
    r <- sas_run(step(n))
    system.time(format(sas_script(r)))[["elapsed"]]
  }
  render(10L)
  t_small <- min(replicate(2, render(30L)))
  t_big <- min(replicate(2, render(120L)))
  # linear gives a ratio of about 4, quadratic about 16
  expect_lt(t_big / max(t_small, 0.05), 10)
})

# a left-nested call chain as a long SAS sum translates to
# (sas_rt_arith(sas_rt_arith(a, a, "+"), a, "+") ...)
cg_nested_sum <- function(n) {
  e <- quote(a)
  for (k in seq_len(n)) {
    e <- rlang::call2("sas_rt_arith", e, quote(a), "+", .at = c(3L, as.integer(k)))
  }
  rlang::call2("<-", quote(x), e)
}

test_that("cg_format() lays out a deep expression as without the width bound", {
  # cg_too_wide() only skips cg_flat() calls whose text cannot fit: the lines
  # are those of the layout that deparses every subtree
  cases <- list(
    cg_nested_sum(12),
    quote(f(a, "é a long string value that is quite wide indeed", b = g(h(1), `odd name`))),
    quote(if (x > 1) y <- sas_rt_arith(a, b, "+") else z <- c(1, 2, 3)),
    quote({
      a <- mutate(df, x = 1, y = 2)
      b <- f(very_long_argument_name_one, very_long_argument_name_two, three)
    }),
    cg_pipe(quote(df), list(quote(mutate(x = 1)), quote(filter(a > 2))), target = "out")
  )
  unbounded <- function(e, limit) FALSE
  for (e in cases) {
    for (w in c(20L, 40L, 80L)) {
      be <- cg_backend(width = w)
      got <- cg_emit(be, e)
      ref <- with_mocked_bindings(cg_emit(be, e), cg_too_wide = unbounded)
      expect_identical(got, ref)
    }
  }
})

test_that("cg_format() work grows linearly with the depth of an expression", {
  # every level deparsed its whole subtree before (cg_flat() of the subtree to
  # see whether it fits): the nodes handed to cg_flat() grew with depth^2
  flat <- cg_flat
  nodes <- 0
  local_mocked_bindings(cg_flat = function(e) {
    nodes <<- nodes + length(all.names(cg_lang(e)))
    flat(e)
  })
  work <- function(n) {
    nodes <<- 0
    cg_emit(cg_backend(), cg_nested_sum(n))
    nodes
  }
  expect_lt(work(200) / work(50), 6)
})

test_that("tidy_anchor_lines() finds each column's line as a grep() per column", {
  txt <- c(
    "a <- df |>",
    "  mutate(",
    "    x = 1,",
    "    y.1 = sas_rt_arith(x, 2, \"+\"),",
    "    x = 3,",
    "    `odd name` = 4",
    "  )"
  )
  cols <- c("x", "y.1", "z", "odd name")
  ref <- vapply(cols, function(nm) grep(paste0("^ +", nm, " = "), txt)[1], 1L)
  expect_identical(tidy_anchor_lines(cols, txt), unname(ref))
  expect_identical(tidy_anchor_lines(c("x", "q"), "a <- mutate(df, x = 1)"), c(1L, 1L))
  expect_identical(tidy_anchor_lines(character(), txt), integer())
})

test_that("tidy_anchor_lines() matches a column name exactly, not as a pattern", {
  # the earlier grep() read the "." of first.g as any character, so first.g
  # anchored to the line of firstag
  txt <- c(
    "  mutate(",
    "    firstag = 1,",
    "    first.g = 2,",
    "    lastxg = 3",
    "  )"
  )
  expect_identical(tidy_anchor_lines(c("first.g", "firstag", "last.g"), txt), c(3L, 2L, NA))
})

test_that("tidy_anchor_lines() time grows linearly with the columns", {
  skip_if_not_perf()
  # a grep() per column over the item's lines took time n^2
  lines <- function(n) {
    c("a <- df |>", "  mutate(", sprintf("    x%d = %d,", seq_len(n), seq_len(n)), "  )")
  }
  t <- function(n) {
    nm <- paste0("x", rev(seq_len(n)))
    txt <- lines(n)
    min(replicate(3, system.time(tidy_anchor_lines(nm, txt))[["elapsed"]]))
  }
  expect_lt(t(20000) / max(t(5000), 0.01), 10)
})

test_that("dsir_preds() gives the predecessors a %in% per block pair gave", {
  # an IF/ELSE chain: each test block branches to its THEN block and the next
  # test; every THEN block jumps to the end; a duplicate edge and an exit
  chain <- function(n) {
    ids <- c(paste0("t", seq_len(n)), paste0("s", seq_len(n)), "end")
    succ <- c(
      lapply(seq_len(n), function(k) c(paste0("s", k), if (k < n) paste0("t", k + 1L) else "end")),
      lapply(seq_len(n), function(k) "end"),
      list(c("t1", "t1", "exit"))
    )
    list(ids = ids, succ = succ)
  }
  g <- chain(30)
  ref <- lapply(stats::setNames(g$ids, g$ids), function(id) {
    g$ids[vapply(g$succ, function(s) id %in% s, NA)]
  })
  expect_identical(dsir_preds(g$ids, g$succ), ref)
  expect_identical(dsir_preds(character(), list()), stats::setNames(list(), character()))
})

test_that("dsir_preds() time grows linearly with the blocks", {
  skip_if_not_perf()
  # a %in% per block pair took time n^2 in a long IF/ELSE chain
  t <- function(n) {
    ids <- paste0("b", seq_len(n))
    succ <- lapply(seq_len(n), function(k) ids[c(k %% n + 1L, (k + 1L) %% n + 1L)])
    min(replicate(3, system.time(dsir_preds(ids, succ))[["elapsed"]]))
  }
  expect_lt(t(20000) / max(t(5000), 0.01), 10)
})

# the dominator iteration dsir_facts() used before dsir_dom_fixpoint() (name
# sets in block order), kept as the reference
dom_sets_by_name <- function(ids, edges, fixed, none) {
  edges <- stats::setNames(edges, ids)
  d <- lapply(stats::setNames(ids, ids), function(id) if (fixed[[match(id, ids)]]) id else ids)
  repeat {
    changed <- FALSE
    for (id in ids[!fixed]) {
      p <- edges[[id]]
      new <- if (length(p)) {
        union(id, Reduce(intersect, d[p]))
      } else if (none == "self") {
        id
      } else {
        ids
      }
      if (!setequal(new, d[[id]])) {
        d[[id]] <- new
        changed <- TRUE
      }
    }
    if (!changed) break
  }
  d
}

# a step's control flow: n DO loops one after the other (header -> body ->
# header, header -> next), with forward jumps, an unreachable block and an
# end block
loops_cfg <- function(n, seed = 1) {
  set.seed(seed)
  ids <- c("entry", paste0(rep(c("h", "b"), n), rep(seq_len(n), each = 2)), "end", "dead")
  succ <- list(entry = "h1", end = character(), dead = c("b1", "end"))
  for (k in seq_len(n)) {
    nxt <- if (k < n) paste0("h", k + 1L) else "end"
    succ[[paste0("h", k)]] <- c(paste0("b", k), nxt)
    jump <- if (k < n && runif(1) < 0.3) paste0("b", sample(k:n, 1)) else character()
    succ[[paste0("b", k)]] <- unique(c(paste0("h", k), jump))
  }
  succ <- succ[ids]
  list(ids = ids, succ = unname(succ), end = ids == "end")
}

test_that("dsir_dom_fixpoint() gives the sets of the name-set iteration", {
  same_sets <- function(a, b) {
    expect_identical(names(a), names(b))
    for (k in names(a)) {
      expect_setequal(a[[k]], b[[k]])
    }
  }
  for (seed in 1:5) {
    g <- loops_cfg(12, seed)
    preds <- dsir_preds(g$ids, g$succ)
    rpo <- dsir_rpo(g$ids, "entry", g$succ)
    expect_setequal(rpo, seq_along(g$ids))
    same_sets(
      dsir_dom_fixpoint(g$ids, preds, fixed = g$ids == "entry", none = "self", order = rpo),
      dom_sets_by_name(g$ids, unname(preds), g$ids == "entry", "self")
    )
    same_sets(
      dsir_dom_fixpoint(g$ids, g$succ, fixed = g$end, none = "all", order = rev(rpo)),
      dom_sets_by_name(g$ids, g$succ, g$end, "all")
    )
  }
  # an edge to a name that is not a block empties the intersection
  same_sets(
    dsir_dom_fixpoint(c("a", "b"), list("zz", "a"), fixed = c(FALSE, TRUE), none = "all"),
    list(a = "a", b = "b")
  )
})

test_that("sas_analyze() time grows linearly with the DO loops of a step", {
  skip_if_not_perf()
  # the dominator sets of the loop form (before unrolling) took time n^3:
  # 25 -> 100 loops took 18 times as long
  step <- function(n) {
    body <- unlist(lapply(seq_len(n), function(k) {
      c(
        sprintf("array a%d{3} a%d_1-a%d_3;", k, k, k),
        sprintf("do i = 1 to 3; a%d{i} = i * x; end;", k)
      )
    }))
    sas_parse(paste(c("data b; set a;", body, "run;"), collapse = "\n"))$steps[[1]]
  }
  meta <- list(a = meta_from_df(data.frame(x = c(1, 2))))
  t <- function(n) {
    st <- step(n)
    min(replicate(2, system.time(sas_analyze(st, meta))[["elapsed"]]))
  }
  expect_lt(t(100) / max(t(25), 0.05), 10)
})

test_that("a step's translation time grows linearly with its BY variables", {
  skip_if_not_perf()
  # the unused FIRST./LAST. pass gathered, for each column, the names read by
  # every later column: 25 -> 100 BY variables took 28 times as long
  by_step <- function(n) {
    v <- paste0("b", seq_len(n))
    df <- as.data.frame(stats::setNames(rep(list(c(1, 1, 2)), n), v))
    code <- paste(
      c(
        "data b;",
        "  set a;",
        paste0("  by ", paste(v, collapse = " "), ";"),
        sprintf("  if first.%s then f = 1;", v[n]),
        "run;"
      ),
      collapse = "\n"
    )
    list(code = code, work = list(a = df))
  }
  t <- function(n) {
    x <- by_step(n)
    min(replicate(2, system.time(sas_translate(x$code, work = x$work))[["elapsed"]]))
  }
  t(10)
  expect_lt(t(100) / max(t(25), 0.05), 10)
})

dl_parser <- function(n) {
  new_parser(data.frame(
    type = c("name", "semi", rep("datalines", n), "datalines_end"),
    value = c("datalines", ";", sprintf("%d %d", seq_len(n), seq_len(n) %% 7L), ";"),
    line = c(3L, 3L, 3L + seq_len(n), as.integer(n) + 4L),
    col = 1L
  ))
}

test_that("parse_datalines() takes the run of data lines in order", {
  dl <- parse_datalines(dl_parser(3))
  expect_identical(dl$lines, c("1 1", "2 2", "3 3"))
  expect_identical(dl$line_no, 4:6)
  expect_identical(dl$end_no, 7L)
  dl <- parse_datalines(dl_parser(0))
  expect_identical(dl$lines, character())
  expect_identical(dl$end_no, 4L)
})

test_that("parse_datalines() time grows linearly with the data lines", {
  skip_if_not_perf()
  # a c() per line took time n^2: 100,000 lines took about 3 minutes
  t <- function(n) {
    min(replicate(2, {
      p <- dl_parser(n)
      system.time(parse_datalines(p))[["elapsed"]]
    }))
  }
  expect_lt(t(80000) / max(t(20000), 0.01), 10)
})

test_that("sas_rt_read_input() reads the records of a stub reader", {
  # END= values were appended with c() per record: time n^2 in the records
  # (100,000 DATALINES records spent minutes there); the record reader is a
  # stub here, so the loop itself is timed
  local_mocked_bindings(
    sas_rt_input_stmt = function(inf, vars, spec) {
      if (inf$r >= inf$nrec) {
        rlang::abort("end", class = "sasonr_stop")
      }
      inf$r <- inf$r + 1L
      vars$x <- inf$r
      vars
    },
    sas_rt_input_at_end = function(inf) as.numeric(inf$r >= inf$nrec)
  )
  spec <- list(items = list(list(k = "var", name = "x", char = FALSE)))
  inf <- new.env()
  inf$r <- 0L
  inf$nrec <- 3L
  inf$hold <- ""
  out <- sas_rt_read_input(inf, spec, end_var = "e")
  expect_identical(out$x, c(1, 2, 3))
  expect_identical(out$e, c(0, 0, 1))
  expect_lt(t(40000) / max(t(10000), 0.05), 10)
})

test_that("sas_rt_read_input() time grows linearly with the records", {
  skip_if_not_perf()
  # END= values were appended with c() per record: time n^2 in the records
  # (100,000 DATALINES records spent minutes there); the record reader is a
  # stub here, so the loop itself is timed
  local_mocked_bindings(
    sas_rt_input_stmt = function(inf, vars, spec) {
      if (inf$r >= inf$nrec) {
        rlang::abort("end", class = "sasonr_stop")
      }
      inf$r <- inf$r + 1L
      vars$x <- inf$r
      vars
    },
    sas_rt_input_at_end = function(inf) as.numeric(inf$r >= inf$nrec)
  )
  spec <- list(items = list(list(k = "var", name = "x", char = FALSE)))
  t <- function(n) {
    min(replicate(2, {
      inf <- new.env()
      inf$r <- 0L
      inf$nrec <- n
      inf$hold <- ""
      system.time(out <- sas_rt_read_input(inf, spec, end_var = "e"))[["elapsed"]]
    }))
  }
  inf <- new.env()
  inf$r <- 0L
  inf$nrec <- 3L
  inf$hold <- ""
  out <- sas_rt_read_input(inf, spec, end_var = "e")
  expect_identical(out$x, c(1, 2, 3))
  expect_identical(out$e, c(0, 0, 1))
  expect_lt(t(40000) / max(t(10000), 0.05), 10)
})

test_that("lst_paginate() writes pages with titles, marks and breaks", {
  o <- list(formdlim = "", linesize = 40L, center = FALSE)
  lst <- lst_c(
    lst_title_mark("T1"),
    lst_lines(c("", "a", "b", "")),
    lst_page_break(),
    lst_lines(c("c")),
    lst_page_break(),
    lst_page_break()
  )
  expect_identical(lst_paginate(lst, o, TRUE), c("T1", "", "a", "b", "\f", "T1", "", "c"))
  expect_identical(lst_paginate(lst, o, FALSE)[1], "\f")
  expect_identical(lst_paginate(lst_lines(character()), o, TRUE), character())
})

test_that("lst_paginate() time grows linearly with the lines and pages", {
  skip_if_not_perf()
  # a c() per line and per page took time n^2 (PROC PRINT of 100,000 rows
  # spent a third of its time there); so did lst_c() of many parts and the
  # centring of many units
  o <- list(formdlim = "", linesize = 80L, center = TRUE)
  lst_of <- function(n) {
    do.call(lst_c, rep(list(lst_lines(sprintf("row %d", 1:50)), lst_page_break()), n / 50))
  }
  t <- function(n) {
    min(replicate(2, system.time(lst_paginate(lst_of(n), o, TRUE))[["elapsed"]]))
  }
  expect_lt(t(40000) / max(t(10000), 0.05), 10)
  tc <- function(k) {
    x <- lst_lines(sprintf("%*s", seq_len(k) %% 30L, "x"))
    min(replicate(2, system.time(lst_center(x, 80L))[["elapsed"]]))
  }
  expect_lt(tc(8000) / max(tc(2000), 0.01), 10)
})

test_that("a wide PROC SQL SELECT gives its columns", {
  # every expression bound every column of the table, and every column
  # reference scanned all columns: 2,000 columns took about 3 minutes
  wide <- function(n) {
    df <- as.data.frame(stats::setNames(rep(list(c(1, 2, 3)), n), paste0("v", seq_len(n))))
    sel <- paste(sprintf("v%d + 1 as w%d", seq_len(n), seq_len(n)), collapse = ", ")
    list(
      code = paste0("proc sql; create table s as select ", sel, " from a; quit;"),
      work = list(a = df)
    )
  }
  x <- wide(3)
  res <- sas_run(x$code, work = x$work)
  expect_identical(res$work$s$w3, c(2, 3, 4))
})

test_that("a PROC SQL SELECT's time grows linearly with its columns", {
  skip_if_not_perf()
  # every expression bound every column of the table, and every column
  # reference scanned all columns: 2,000 columns took about 3 minutes
  wide <- function(n) {
    df <- as.data.frame(stats::setNames(rep(list(c(1, 2, 3)), n), paste0("v", seq_len(n))))
    sel <- paste(sprintf("v%d + 1 as w%d", seq_len(n), seq_len(n)), collapse = ", ")
    list(
      code = paste0("proc sql; create table s as select ", sel, " from a; quit;"),
      work = list(a = df)
    )
  }
  x <- wide(3)
  res <- sas_run(x$code, work = x$work)
  expect_identical(res$work$s$w3, c(2, 3, 4))
  t <- function(n) {
    x <- wide(n)
    min(replicate(2, system.time(sas_run(x$code, work = x$work))[["elapsed"]]))
  }
  expect_lt(t(200) / max(t(50), 0.05), 10)
})

test_that("classify_step() plans the sums", {
  # every sum and retained variable scanned every statement for its
  # assignments and reads: 400 sum statements took 30 s to classify
  meta <- list(a = meta_from_df(data.frame(x = c(1, 2))))
  an_of <- function(n) {
    code <- paste(
      c(
        "data b; set a;",
        sprintf("s%d + x;", seq_len(n)),
        sprintf("retain r%d 0;", seq_len(n)),
        "run;"
      ),
      collapse = "\n"
    )
    sas_analyze(sas_parse(code)$steps[[1]], meta)
  }
  an <- an_of(3)
  expect_named(classify_step(an)$sum_plan, c("s1", "s2", "s3"))
})

test_that("classify_step() time grows linearly with sum and RETAIN statements", {
  skip_if_not_perf()
  # every sum and retained variable scanned every statement for its
  # assignments and reads: 400 sum statements took 30 s to classify
  meta <- list(a = meta_from_df(data.frame(x = c(1, 2))))
  an_of <- function(n) {
    code <- paste(
      c(
        "data b; set a;",
        sprintf("s%d + x;", seq_len(n)),
        sprintf("retain r%d 0;", seq_len(n)),
        "run;"
      ),
      collapse = "\n"
    )
    sas_analyze(sas_parse(code)$steps[[1]], meta)
  }
  an <- an_of(3)
  expect_named(classify_step(an)$sum_plan, c("s1", "s2", "s3"))
  t <- function(n) {
    an <- an_of(n)
    min(replicate(2, system.time(classify_step(an))[["elapsed"]]))
  }
  expect_lt(t(200) / max(t(50), 0.05), 10)
})

test_that("no function of the package calls rlang::is_installed()", {
  # about 7 ms per call: the IDE probes of every submission and the import of
  # every numeric column paid it (pkg_installed() takes microseconds)
  ns <- asNamespace("sasonr")
  fns <- Filter(function(f) is.function(get(f, ns)), ls(ns, all.names = TRUE))
  calls <- fns[vapply(fns, function(f) "is_installed" %in% all.names(body(get(f, ns))), TRUE)]
  expect_identical(calls, character())
})

test_that("a step copies the columns it reads", {
  # importing the member and forming the output replaced one column at a time
  # through a tibble's [[<-, which checks the whole data frame
  wide <- function(n) as.data.frame(stats::setNames(rep(list(c(1, 2)), n), paste0("v", seq_len(n))))
  code <- "data b; set a; y = 1; run;"
  res <- sas_run(code, work = list(a = wide(3)))
  expect_identical(names(res$work$b), c("v1", "v2", "v3", "y"))
})

test_that("a step's run time grows linearly with the columns it copies", {
  skip_if_not_perf()
  # importing the member and forming the output replaced one column at a time
  # through a tibble's [[<-, which checks the whole data frame
  wide <- function(n) as.data.frame(stats::setNames(rep(list(c(1, 2)), n), paste0("v", seq_len(n))))
  code <- "data b; set a; y = 1; run;"
  res <- sas_run(code, work = list(a = wide(3)))
  expect_identical(names(res$work$b), c("v1", "v2", "v3", "y"))
  t <- function(n) {
    a <- wide(n)
    min(replicate(2, system.time(sas_run(code, work = list(a = a)))[["elapsed"]]))
  }
  t(50)
  expect_lt(t(400) / max(t(100), 0.05), 10)
})

test_that("FIRST. and LAST. of every BY variable match the calls on the key prefixes", {
  a <- data.frame(
    g = c(NA, NA, 1, 1, 1, 2, 2),
    h = c("c", "c", "a", "a", "b", "b", "b"),
    k = c(3, 4, 1, 2, 2, 2, 2)
  )
  code <- paste(
    "data b; set a; by g h k;",
    "fg = first.g; lg = last.g; fh = first.h; lh = last.h; fk = first.k; lk = last.k;",
    "run;"
  )
  b <- sas_run(code, work = list(a = a))$work$b
  expect_identical(b$fg, sas_by_first(a$g))
  expect_identical(b$lg, sas_by_last(a$g))
  expect_identical(b$fh, sas_by_first(a$g, a$h))
  expect_identical(b$lh, sas_by_last(a$g, a$h))
  expect_identical(b$fk, sas_by_first(a$g, a$h, a$k))
  expect_identical(b$lk, sas_by_last(a$g, a$h, a$k))
})

test_that("a step's run time grows linearly with its BY variables", {
  skip_if_not_perf()
  # FIRST./LAST. of the k-th BY variable compared the first k keys again:
  # time n^2 in the BY variables
  by_run <- function(n) {
    v <- paste0("b", seq_len(n))
    df <- as.data.frame(stats::setNames(rep(list(rep(1, 300)), n), v))
    df[[v[n]]] <- (1:300) %/% 10
    code <- paste0(
      "data b; set a; by ",
      paste(v, collapse = " "),
      "; if first.",
      v[n],
      " then f = 1; run;"
    )
    min(replicate(2, system.time(sas_run(code, work = list(a = df)))[["elapsed"]]))
  }
  by_run(10)
  expect_lt(by_run(200) / max(by_run(50), 0.05), 10)
})

test_that("env_append() appends to a list held in an environment", {
  # `env$x[[n + 1]] <- v` from a function copied the list per call: the log
  # events of a %DO loop with MLOGIC took time n^2
  e <- new.env()
  env_append(e, "x", 1)
  env_append(e, "x", NULL)
  expect_identical(e$x, list(1, NULL))
})

test_that("env_append() grows a list held in an environment in linear time", {
  skip_if_not_perf()
  # `env$x[[n + 1]] <- v` from a function copied the list per call: the log
  # events of a %DO loop with MLOGIC took time n^2
  e <- new.env()
  env_append(e, "x", 1)
  env_append(e, "x", NULL)
  expect_identical(e$x, list(1, NULL))
  t <- function(n) {
    min(replicate(2, {
      e <- new.env()
      e$x <- list()
      system.time(
        for (i in seq_len(n)) {
          env_append(e, "x", i)
        }
      )[["elapsed"]]
    }))
  }
  expect_lt(t(80000) / max(t(20000), 0.02), 10)
})

test_that("a macro %DO loop assigns its iterations", {
  # the macro sink appended each piece of text, its source maps and each log
  # event (MLOGIC, SYMBOLGEN) by copying a growing vector or list
  code <- function(n) {
    paste(
      "options mprint mlogic symbolgen;",
      "%macro m; data a; %do i = 1 %to",
      n,
      "; x&i = &i; %end; run; %mend m;",
      "%m"
    )
  }
  r <- sas_run(code(3))
  expect_identical(r$work$a$x3, 3)
})

test_that("a macro %DO loop's run time grows linearly with its iterations", {
  skip_if_not_perf()
  # the macro sink appended each piece of text, its source maps and each log
  # event (MLOGIC, SYMBOLGEN) by copying a growing vector or list
  code <- function(n) {
    paste(
      "options mprint mlogic symbolgen;",
      "%macro m; data a; %do i = 1 %to",
      n,
      "; x&i = &i; %end; run; %mend m;",
      "%m"
    )
  }
  r <- sas_run(code(3))
  expect_identical(r$work$a$x3, 3)
  t <- function(n) min(replicate(2, system.time(sas_run(code(n)))[["elapsed"]]))
  t(20)
  expect_lt(t(200) / max(t(50), 0.05), 10)
})

test_that("chr_order_key() keys stay short", {
  # one long value with a byte below the blank once padded every value to
  # its width: time and memory n * width
  vals <- function(n) c(rep("ab", n), strrep("x", 2000), "a\002")
  expect_lt(sum(nchar(chr_order_key(vals(1000)), "bytes")), 12000)
})

test_that("chr_order_key() is linear in the total length of the values", {
  skip_if_not_perf()
  # one long value with a byte below the blank once padded every value to
  # its width: time and memory n * width
  vals <- function(n) c(rep("ab", n), strrep("x", 2000), "a\002")
  expect_lt(sum(nchar(chr_order_key(vals(1000)), "bytes")), 12000)
  t <- function(n) {
    x <- vals(n)
    min(replicate(2, system.time(chr_order_key(x))[["elapsed"]]))
  }
  t(1000)
  expect_lt(t(80000) / max(t(20000), 0.02), 10)
})

test_that("env_append_vec() appends as c() does", {
  e <- new.env()
  env_append_vec(e, "x", 3L)
  env_append_vec(e, "x", c(4L, NA_integer_))
  env_append_vec(e, "x", integer())
  expect_identical(e$x, c(3L, 4L, NA_integer_))
  env_append_vec(e, "x", 2.5)
  expect_identical(e$x, c(3, 4, NA, 2.5))
})

test_that("macro trace lines wait for their step in order", {
  # a c() per MPRINT, MLOGIC or SYMBOLGEN line copied the waiting lines: a
  # %DO loop of 4,000 traced statements spent a sixth of its time there
  fill <- function(n) {
    eng <- new.env()
    eng$execute <- TRUE
    eng$program <- list(lines = "x")
    ses <- new.env()
    ses$frames <- list(list(name = "m"))
    for (k in seq_len(n)) {
      script_record_put(eng, ses, paste("MPRINT(M):  x", k), k)
    }
    eng
  }
  eng <- fill(3L)
  expect_identical(
    vapply(eng$script_puts, `[[`, "", "text"),
    paste("MPRINT(M):  x", 1:3)
  )
  expect_identical(vapply(eng$script_puts, `[[`, 0L, "line"), 1:3)
})

test_that("macro trace lines wait for their step in order, in linear time", {
  skip_if_not_perf()
  # a c() per MPRINT, MLOGIC or SYMBOLGEN line copied the waiting lines: a
  # %DO loop of 4,000 traced statements spent a sixth of its time there
  fill <- function(n) {
    eng <- new.env()
    eng$execute <- TRUE
    eng$program <- list(lines = "x")
    ses <- new.env()
    ses$frames <- list(list(name = "m"))
    for (k in seq_len(n)) {
      script_record_put(eng, ses, paste("MPRINT(M):  x", k), k)
    }
    eng
  }
  eng <- fill(3L)
  expect_identical(
    vapply(eng$script_puts, `[[`, "", "text"),
    paste("MPRINT(M):  x", 1:3)
  )
  expect_identical(vapply(eng$script_puts, `[[`, 0L, "line"), 1:3)
  t <- function(n) min(replicate(2, system.time(fill(n))[["elapsed"]]))
  expect_lt(t(20000) / max(t(5000), 0.05), 10)
})

test_that("a step's translation time grows linearly with expression length and nesting", {
  skip_if_not_perf()
  # every analysis and generation level recursed (R's evaluation stacks ran
  # out at a few hundred levels) and long expressions were copied per level;
  # linear gives a ratio of about 4, quadratic about 16 (faster of two runs)
  long <- function(n) {
    paste(
      c("data a;", "  a = 1;", paste0("  x = ", paste(rep("a", n), collapse = " + "), ";"), "run;"),
      collapse = "\n"
    )
  }
  deep <- function(n) {
    paste(
      c(
        "data a;",
        "  a = 1;",
        paste0("  x = ", strrep("(a - ", n), "a", strrep(")", n), ";"),
        "run;"
      ),
      collapse = "\n"
    )
  }
  t <- function(code) min(replicate(2, system.time(sas_translate(code))[["elapsed"]]))
  expect_lt(t(long(300L)) / max(t(long(75L)), 0.05), 10)
  expect_lt(t(deep(600L)) / max(t(deep(150L)), 0.05), 10)
})

test_that("reg_var() keeps the order and values of the variables it registers", {
  st <- new_state(list())
  st$info <- info_store()
  reg_var(st, "b", "num")
  reg_var(st, "a", "char", 4L)
  reg_var(st, "b", retained = TRUE)
  reg_var(st, "c")
  st$info[["c"]]$type <- "num"
  info <- info_as_list(st$info, st$order)
  expect_identical(st$order, c("b", "a", "c"))
  expect_identical(names(info), c("b", "a", "c"))
  expect_identical(info$a$len, 4L)
  expect_true(info$b$retained)
  expect_identical(info$c$type, "num")
  # a named list (the state of other steps) stays a list
  st2 <- new_state(list())
  reg_var(st2, "x", "num")
  reg_var(st2, "y", "char", 2L)
  expect_identical(names(st2$info), c("x", "y"))
  expect_identical(info_as_list(st2$info, st2$order), st2$info)
})

test_that("reg_var() time grows linearly with the variables of a step", {
  skip_if_not_perf()
  # a named list grown by name in the analysis state was copied per new
  # variable: 5,000 -> 20,000 variables took 16 times as long
  t <- function(n) {
    nm <- paste0("v", seq_len(n))
    min(replicate(2, {
      st <- new_state(list())
      st$info <- info_store()
      system.time(
        for (v in nm) {
          reg_var(st, v, "num")
        }
      )[["elapsed"]]
    }))
  }
  t(1000)
  expect_lt(t(20000) / max(t(5000), 0.05), 8)
})

test_that("list_lookup() gives what [[ gives for each name", {
  lst <- list(a = 1, b = NULL, c = "x", a = 2, 3)
  keys <- c("a", "b", "c", "d", "", NA, "a")
  expect_identical(
    list_lookup(lst, keys),
    lapply(keys, function(k) if (is.na(k) || !nzchar(k)) NULL else lst[[k]])
  )
  expect_identical(list_lookup(list(), c("a", "b")), list(NULL, NULL))
  expect_identical(list_lookup(lst, character()), list())
})

# drop_dead_inits() before the pending names became flags
drop_dead_inits_setdiff <- function(stages, k0) {
  pending <- names(stages[[k0]]$code)
  dead <- character()
  strings <- function(e) {
    if (is.character(e)) {
      return(e)
    }
    if (is.call(e) || is.pairlist(e)) {
      return(unlist(lapply(as.list(e), strings)))
    }
    character()
  }
  k <- k0 + 1L
  while (k <= length(stages) && stages[[k]]$kind == "mutate" && length(pending)) {
    code <- stages[[k]]$code
    for (j in seq_along(code)) {
      e <- code[[j]]
      used <- c(all.names(e), strings(e))
      if (any(c("pick", "across", "all_of", "get") %in% used)) {
        pending <- character()
        break
      }
      v <- names(code)[j]
      if (v %in% pending && !v %in% used) {
        dead <- c(dead, v)
      }
      pending <- setdiff(pending, c(used, v))
    }
    k <- k + 1L
  }
  if (!length(dead)) {
    return(stages)
  }
  keep <- !names(stages[[k0]]$code) %in% dead
  if (!any(keep)) {
    return(stages[-k0])
  }
  stages[[k0]]$code <- stages[[k0]]$code[keep]
  stages
}

test_that("drop_dead_inits() drops the initial values the setdiff() pass dropped", {
  mut <- function(...) list(kind = "mutate", code = list(...))
  # fmt: skip
  cases <- list(
    list(mut(a = NA, b = NA, c = ""), mut(a = 1, x = quote(b + 1)), mut(c = "z", b = 2)),
    list(mut(a = NA, b = NA), mut(a = quote(a + 1), b = 3)),
    list(mut(a = NA, b = NA), mut(z = quote(get("a")), a = 1, b = 2)),
    list(mut(a = NA, a = 0, b = NA), mut(a = 1), list(kind = "filter", code = quote(b > 1)), mut(b = 1)),
    list(mut(a = NA, b = NA), mut(a = 1, b = 2)),
    list(mut(a = NA), mut(y = "a", a = 1))
  )
  for (s in cases) {
    expect_identical(drop_dead_inits(s, 1L), drop_dead_inits_setdiff(s, 1L))
  }
})

test_that("drop_dead_inits() time grows linearly with the columns", {
  skip_if_not_perf()
  stages_of <- function(n) {
    v <- paste0("w", seq_len(n))
    list(
      list(kind = "mutate", code = stats::setNames(rep(list(NA_real_), n), v)),
      list(
        kind = "mutate",
        code = stats::setNames(lapply(seq_len(n), function(k) call("+", quote(x), k)), v)
      )
    )
  }
  t <- function(n) {
    s <- stages_of(n)
    min(replicate(2, system.time(drop_dead_inits(s, 1L))[["elapsed"]]))
  }
  t(500)
  expect_lt(t(8000) / max(t(2000), 0.05), 8)
})

# render_pipeline() before the runs of mutate stages were combined at once
render_pipeline_append <- function(target, src, stages) {
  merged <- list()
  for (s in stages) {
    k <- length(merged)
    if (s$kind == "mutate" && k > 0 && merged[[k]]$kind == "mutate") {
      merged[[k]]$code <- c(merged[[k]]$code, s$code)
    } else {
      merged <- c(merged, list(s))
    }
  }
  x <- src
  for (s in merged) {
    st <- switch(
      s$kind,
      mutate = rlang::call2(quote(dplyr::mutate), !!!s$code),
      filter = rlang::call2(quote(dplyr::filter), s$code),
      raw = s$code
    )
    x <- cgi_pipe(x, st)
  }
  cgi_assign(target, x)
}

test_that("render_pipeline() combines each run of mutate stages as before", {
  mut <- function(...) list(kind = "mutate", code = list(...))
  stages <- list(
    mut(a = 1),
    mut(b = 2, c = 3),
    list(kind = "filter", code = quote(a > 0)),
    mut(d = 4),
    list(kind = "raw", code = quote(dplyr::ungroup())),
    mut(e = 5),
    mut(f = 6)
  )
  for (s in list(stages, stages[1], stages[3], stages[c(3, 1, 2)], stages[c(1, 5)])) {
    expect_identical(
      render_pipeline(".df", cgi(quote(.in)), s),
      render_pipeline_append(".df", cgi(quote(.in)), s)
    )
  }
})

test_that("frame_assigned() lists the assigned roots in order", {
  code <- quote({
    a <- 1
    pdv$b <- 2
    if (x) {
      c[[1]] <- f(d <- 3)
    }
    e <- 4
  })
  expect_identical(frame_assigned(code), c("a", "pdv", "c", "d", "e"))
})

test_that("frame_assigned() lists the assigned roots in order, in linear time", {
  skip_if_not_perf()
  code <- quote({
    a <- 1
    pdv$b <- 2
    if (x) {
      c[[1]] <- f(d <- 3)
    }
    e <- 4
  })
  expect_identical(frame_assigned(code), c("a", "pdv", "c", "d", "e"))
  # the names were appended part by part: 5,000 -> 20,000 statements took
  # 16 times as long
  block <- function(n) {
    rlang::call2("{", !!!lapply(seq_len(n), function(k) call("<-", as.name(paste0("v", k)), k)))
  }
  t <- function(n) {
    b <- block(n)
    min(replicate(2, system.time(frame_assigned(b))[["elapsed"]]))
  }
  t(1000)
  expect_lt(t(10000) / max(t(2500), 0.05), 8)
})

test_that("functions written for many variables are compiled in pieces with the same effect", {
  n <- 300L
  vars <- paste0("v", seq_len(n))
  proto <- stats::setNames(c(as.list(as.numeric(seq_len(n - 1L))), list("a")), vars)
  b <- out_buffer(proto, 4L)
  w <- out_writer(b)
  pdv <- list2env(proto)
  w(pdv, 2L)
  expect_identical(b$cols[[1]][[2]], 1)
  expect_identical(b$cols[[n]][[2]], "a")
  expect_identical(b$cols[[200]][[2]], 200)
  # a wrong type stops with the columns put back
  pdv$v300 <- 1
  expect_error(w(pdv, 3L), "another type")
  expect_length(b$cols, n)
  cols <- lapply(seq_len(n), function(j) as.numeric(j * 10 + 1:3))
  rd <- obs_reader(cols, vars)
  pdv2 <- new.env()
  rd(pdv2, 2L)
  expect_identical(pdv2$v1, 12)
  expect_identical(pdv2$v300, 3002)
  expect_identical(length(ls(pdv2)), n)
})

test_that("PROC SQL moments of all groups at once equal the one-group kernel", {
  set.seed(11)
  # many groups, so the grouped path runs
  sz <- c(1L, 2L, 3L, 1L, 70L, 300L, 5L, rep(1:4, 20))
  gid <- sample(rep.int(seq_along(sz), sz))
  v <- round(rnorm(length(gid), 50, 20), 3)
  v[gid == 1L] <- -0
  v[which(gid == 7L)[2]] <- -0
  v[3] <- NA
  G <- length(sz) + 1L # the last group is empty
  for (fn in sql_moment_fns) {
    for (dist in c(FALSE, TRUE)) {
      one <- vapply(
        seq_len(G),
        function(g) {
          x <- v[gid == g & !is.na(v)]
          if (dist) {
            x <- sort(unique(x))
          }
          stats_sql_moment(fn, x)
        },
        1
      )
      expect_identical(sql_r_moment(fn, v, gid, G, distinct = dist), one)
    }
  }
})

test_that("PROC SQL grouped moments grow linearly with the number of groups", {
  skip_if_not_perf()
  # (Once a loop over the groups at ~600 us each; the speed measurements are
  # archived, not rerun.)
  t <- function(G) {
    gid <- rep(seq_len(G), each = 5L)
    v <- (gid %% 97) + seq_along(gid) / 7
    min(replicate(3, system.time(sql_r_moment("std", v, gid, G))[["elapsed"]]))
  }
  expect_lt(t(20000) / max(t(5000), 0.05), 10)
  # every group taken one at a time (an infinite value in each)
  t_inf <- function(G) {
    gid <- rep(seq_len(G), each = 2L)
    v <- rep(c(Inf, 1), G)
    min(replicate(2, system.time(sql_r_moment("sum", v, gid, G))[["elapsed"]]))
  }
  expect_lt(t_inf(10000) / max(t_inf(2500), 0.05), 10)
})

test_that("a fail-loud condition is signalled again without a backtrace", {
  # rlang::cnd_signal() records a backtrace (a walk of the whole call stack)
  # for a condition without one; signal_error() leaves it out on purpose
  e <- tryCatch(
    sas_run("data a; r = put(1/3, best4.); run;"),
    sasonr_unsupported = function(e) e
  )
  expect_s3_class(e, "sasonr_unsupported")
  expect_null(e$trace)
})

# the walk log_max_line() made before it read the tree a level at a time
max_line_by_walk <- function(x) {
  m <- NA_integer_
  list_walk(x, function(y) {
    l <- y[["line"]]
    if (is.numeric(l) && length(l) == 1L && !is.na(l)) {
      m <<- max(m, vctrs::vec_cast(l, integer()), na.rm = TRUE)
    }
  })
  m
}

test_that("log_max_line() gives the largest line of the walk", {
  prog <- sas_parse(paste(
    c(
      "data a;",
      "  set b;",
      "  if x > 1 then do;",
      "    y = substr(c,",
      "      1, 2);",
      "  end;",
      "run;",
      "proc sort data=a; by x; run;"
    ),
    collapse = "\n"
  ))
  for (s in prog$steps) {
    expect_identical(log_max_line(s), max_line_by_walk(s))
  }
  expect_identical(log_max_line(list(a = 1, b = list(line = NA))), NA_integer_)
  expect_identical(log_max_line(list(line = "7", b = list(line = 3L, c = list(line = 5)))), 5L)
})

test_that("log_max_line() time grows linearly with the statements of a step", {
  skip_if_not_perf()
  step <- function(n) {
    sas_parse(paste(
      c(
        "data a;",
        sprintf("  if x > %d then y%d = substr(c, 1, %d);", seq_len(n), seq_len(n), seq_len(n)),
        "run;"
      ),
      collapse = "\n"
    ))$steps[[1]]
  }
  t <- function(n) {
    s <- step(n)
    min(replicate(3, system.time(log_max_line(s))[["elapsed"]]))
  }
  expect_lt(t(4000) / max(t(1000), 0.01), 8)
})

test_that("the lexer skips blanks and block comments as one run", {
  tk <- lex_tokens("x  =\t1 /* a * b */ ;   /**/y=2; /* end */")
  expect_identical(tk$value, c("x", "=", "1", ";", "y", "=", "2", ";"))
  expect_identical(tk$col, c(1L, 4L, 6L, 20L, 28L, 29L, 30L, 31L))
  expect_error(lex_tokens("x = 1; /* open"), "unterminated")
  expect_error(lex_tokens("x = 1; /*"), "unterminated")
})

test_that("lex_tokens() time grows linearly with blanks and comments", {
  skip_if_not_perf()
  txt <- function(n) {
    paste(rep("      x = 1;   /* a comment */   y = 'a b';", n), collapse = "\n")
  }
  t <- function(n) {
    s <- txt(n)
    min(replicate(2, system.time(lex_tokens(s))[["elapsed"]]))
  }
  expect_lt(t(8000) / max(t(2000), 0.01), 8)
})

test_that("mp_next_in() gives the next position of a set, kept per set", {
  src <- mp_src("ab;c(d)")
  expect_identical(mp_next_in(src, 59L), c(3L, 3L, 3L, 8L, 8L, 8L, 8L))
  expect_identical(mp_next_in(src, c(41L, 40L)), c(5L, 5L, 5L, 5L, 5L, 7L, 7L))
  expect_identical(sort(ls(src$next_in)), c("40,41", "59"))
})

test_that("the macro scanner passes text, quotes and comments on unchanged", {
  ses <- sas_session()
  src <- paste(
    c(
      "%let v = 3;",
      "data a; x = &v; /* &v */ c = 'it''s &v'; d = \"&v\"; * &v;",
      "  e = %eval(&v + 1); run;"
    ),
    collapse = "\n"
  )
  r <- sas_run(src)
  expect_identical(r$work$a$x, 3)
  expect_identical(trimws(r$work$a$c), "it's &v")
  expect_identical(trimws(r$work$a$d), "3")
  expect_identical(r$work$a$e, 4)
})

test_that("the macro scan time grows linearly with plain text", {
  skip_if_not_perf()
  prog <- function(n) {
    paste(
      c("data a;", rep("  x = 1 + 2 + 3; c = 'plain text, no macro'; /* note */", n), "run;"),
      collapse = "\n"
    )
  }
  t <- function(n) {
    p <- prog(n)
    min(replicate(2, system.time(sas_translate(p))[["elapsed"]]))
  }
  expect_lt(t(800) / max(t(200), 0.05), 8)
})
