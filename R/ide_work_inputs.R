# The WORK data sets a program reads before it creates them (spec 13, the
# pre-run check of the addins).  A static scan of the program's tokens: one
# pass of the lexer over the submitted text and one walk over its
# statements, so the work is linear in the size of the program.  The run
# itself cannot be reused here: its parse happens step by step after macro
# expansion, so it is not there before the run starts.
#
# Read: SET, MERGE, UPDATE, MODIFY; DATASET: of a hash object; DATA=, BASE=
# (not PROC APPEND), COMPARE=, CNTLIN= of a PROC; FROM and JOIN, INSERT INTO,
# UPDATE, DESCRIBE TABLE, ALTER TABLE and LIKE of PROC SQL.  Created: the
# DATA statement, OUT...= and CNTLOUT= of a PROC (BASE= of PROC APPEND),
# CREATE TABLE / VIEW of PROC SQL.  A name built with a macro variable or a
# macro call, a name list (`a:`, `a1-a3`) and a data set of another library
# are not counted.  Where what follows is not known statically (a macro
# call or %IF in open code, %INCLUDE, CALL EXECUTE, a created name built by
# macro code, PROC DATASETS / COPY), the scan stops: only the reads before
# that point count, so a data set that the rest might create never prompts.

# The WORK members `code` reads and does not create before; NULL when the
# program does not scan.  Cached by the text of the program.
ide_work_reads <- function(code) {
  key <- rlang::hash(code)
  cache <- ide_env$work_reads
  if (is.null(cache)) {
    cache <- ide_env$work_reads <- new.env(parent = emptyenv())
  }
  hit <- cache[[key]]
  if (!is.null(hit)) {
    return(hit$reads)
  }
  reads <- tryCatch(ide_work_scan(code), error = function(e) NULL)
  # a few programs are enough (the one submitted again and again)
  if (length(ls(cache)) >= 20L) {
    rm(list = ls(cache), envir = cache)
  }
  cache[[key]] <- list(reads = reads)
  reads
}

# The members of `reads` that are not in the WORK library of `session`.
ide_work_missing <- function(code, session) {
  reads <- ide_work_reads(code)
  if (!length(reads)) {
    return(character())
  }
  setdiff(reads, tolower(work_members(session)))
}

# The scan.  Returns the lower-case member names, in the order of their
# first read.  Vectorised over the tokens: the references (runs of adjacent
# name / dot / macro tokens), the statements and their depth of
# parentheses are computed once; a loop runs only over the step boundaries.
# Each read has its token position; a creation takes effect at the end of
# its step (of its statement in PROC SQL); a read counts when no creation of
# the same member took effect before it, and when it comes before the point
# where the program stops being known.
ide_work_scan <- function(code) {
  code <- src_utf8(paste(code, collapse = "\n"))
  r <- suppressWarnings(lex_cpp(code, 1L, FALSE))
  if (r$err_kind > 0L) {
    return(NULL)
  }
  kind <- r$type
  raw <- r$value
  n <- length(kind)
  if (n == 0L) {
    return(character())
  }
  is_name <- kind == "name"
  val <- raw
  # (lower case once per distinct name)
  u <- unique(raw[is_name])
  val[is_name] <- tolower(u)[match(raw[is_name], u)]
  prv <- function(x, fill) c(fill, x[-n])
  nxt <- function(x, fill) c(x[-1], fill)

  # references: runs of adjacent name / dot / macro tokens
  refk <- kind %in% c("name", "dot", "macro_var", "macro", "num")
  ec <- r$col + nchar(raw) - 1L
  adj <- c(FALSE, r$line[-1] == r$line[-n] & r$col[-1] == ec[-n] + 1L)
  cont <- refk & adj & prv(refk, FALSE)
  rstart <- refk & !cont
  rend <- refk & !nxt(cont, FALSE)
  starts <- which(rstart)
  ends <- which(rend)
  mac <- cumsum(kind %in% c("macro_var", "macro"))
  len <- ends - starts + 1L
  dyn <- mac[ends] - mac[starts] + (kind[starts] %in% c("macro_var", "macro")) > 0L
  nm <- rep(NA_character_, length(starts))
  one <- len == 1L & kind[starts] == "name"
  nm[one] <- val[starts[one]]
  two <- len == 3L & !dyn
  two[two] <- kind[starts[two]] == "name" &
    kind[starts[two] + 1L] == "dot" &
    kind[starts[two] + 2L] == "name" &
    val[starts[two]] == "work"
  nm[two] <- val[starts[two] + 2L]
  ref_name <- rep(NA_character_, n)
  ref_name[starts] <- nm
  ref_dyn <- logical(n)
  ref_dyn[starts] <- dyn

  # statements
  semi <- kind %in% c("semi", "datalines_end")
  s_from <- c(1L, which(semi) + 1L)
  s_from <- s_from[s_from <= n]
  ns <- length(s_from)
  s_to <- c(which(semi), n)[seq_len(ns)]
  sid <- cumsum(prv(semi, FALSE)) + 1L
  lp <- kind == "lparen"
  rp <- kind == "rparen"
  # (an opening parenthesis is outside, a closing one inside)
  depth <- cumsum(lp) - cumsum(rp) - lp + rp
  k1 <- kind[s_from]
  v1 <- val[s_from]
  w2 <- c(val[pmin(s_from + 1L, n)])
  w2[s_from + 1L > s_to] <- ""

  # macro definitions are skipped; another macro statement (a call, %IF,
  # %INCLUDE) stops the scan
  mv <- ifelse(k1 == "macro", tolower(v1), "")
  open <- cumsum(mv == "%macro") - cumsum(mv == "%mend")
  indef <- open > 0L | mv == "%mend"
  stop_at <- n + 1L
  bad <- which(!indef & nzchar(mv) & !mv %in% c("%let", "%put", "%global", "%local", "%symdel"))
  if (length(bad)) {
    stop_at <- s_from[[bad[[1]]]]
  }

  # steps: mode of each statement and the end of its step
  # (the loop records each step; the statements get their step at once)
  nb <- length(bnd <- which(!indef & k1 == "name" & v1 %in% c("data", "proc", "run", "quit")))
  st_from <- st_to <- st_end <- integer(nb)
  st_mode <- st_p <- character(nb)
  k <- 0L
  cur <- "global"
  for (b in bnd) {
    v <- v1[[b]]
    if (v == "data" || v == "proc") {
      if (cur != "global") {
        st_to[[k]] <- b - 1L
        st_end[[k]] <- s_from[[b]]
      }
      k <- k + 1L
      cur <- if (v == "data") {
        "data"
      } else if (w2[[b]] == "sql") {
        "sql"
      } else {
        "proc"
      }
      st_from[[k]] <- b
      st_mode[[k]] <- cur
      st_p[[k]] <- if (v == "proc") w2[[b]] else ""
    } else if (cur != "global" && (v == "quit" || cur != "sql")) {
      st_to[[k]] <- b
      st_end[[k]] <- s_from[[b]]
      cur <- "global"
    }
  }
  if (cur != "global") {
    st_to[[k]] <- ns
    st_end[[k]] <- n + 1L
  }
  ks <- seq_len(k)
  in_step <- rep(ks, st_to[ks] - st_from[ks] + 1L)
  at <- sequence(st_to[ks] - st_from[ks] + 1L, st_from[ks])
  mode <- rep("global", ns)
  step_end <- rep(n + 1L, ns)
  pname <- rep("", ns)
  mode[at] <- st_mode[in_step]
  step_end[at] <- st_end[in_step]
  pname[at] <- st_p[in_step]
  tmode <- mode[sid]
  tend <- step_end[sid]
  tdepth0 <- depth[s_from][sid]
  stops <- integer()
  pd <- which(
    mode == "proc" & v1 == "proc" & w2 %in% c("datasets", "copy", "cimport", "upload", "download")
  )
  if (length(pd)) {
    stops <- c(stops, s_from[pd])
  }

  reads_pos <- integer()
  reads_nm <- character()
  made_eff <- integer()
  made_nm <- character()
  add_read <- function(pos) {
    pos <- pos[pos <= n]
    ok <- !is.na(ref_name[pos])
    reads_pos <<- c(reads_pos, pos[ok])
    reads_nm <<- c(reads_nm, ref_name[pos[ok]])
  }
  add_made <- function(pos, eff) {
    eff <- eff[pos <= n]
    pos <- pos[pos <= n]
    ok <- !is.na(ref_name[pos])
    made_eff <<- c(made_eff, eff[ok])
    made_nm <<- c(made_nm, ref_name[pos[ok]])
    d <- ref_dyn[pos]
    if (any(d)) stops <<- c(stops, eff[d])
  }
  # an item of a data set list: a reference at the depth of its statement,
  # not an option (`end=eof`, its value) and not a name list (`a:`, `a1-a3`)
  nk <- nxt(kind, "")
  nv <- nxt(val, "")
  pv <- prv(val, "")
  pk <- prv(kind, "")
  item <- rstart &
    depth == tdepth0 &
    !(nk == "op" & nv %in% c("=", ":", "-")) &
    !(pk == "op" & pv %in% c("=", "-"))
  item[starts] <- item[starts] &
    !(nk[ends] == "op" & nv[ends] %in% c("=", ":", "-"))

  # DATA statement: the data sets created (before a slash)
  dst <- which(mode == "data" & k1 == "name" & v1 == "data")
  if (length(dst)) {
    slash <- kind == "op" & val == "/"
    after_slash <- (cumsum(slash) - cumsum(slash)[s_from][sid]) > 0L
    tok <- which(item & sid %in% dst & !after_slash)
    tok <- tok[tok > s_from[sid[tok]]]
    add_made(tok, tend[tok])
  }
  # SET, MERGE, UPDATE, MODIFY (also after THEN / ELSE)
  set_kw <- c("set", "merge", "update", "modify")
  kw <- is_name &
    val %in% set_kw &
    tmode == "data" &
    (seq_len(n) == s_from[sid] | (prv(is_name, FALSE) & pv %in% c("then", "else")))
  if (any(kw)) {
    at <- integer(ns)
    at[sid[kw]] <- which(kw)
    tok <- which(item & at[sid] > 0L & seq_len(n) > at[sid])
    add_read(tok)
  }
  # DATASET: of a hash object
  hs <- which(is_name & val == "dataset" & nk == "op" & nv == ":" & tmode == "data")
  hs <- hs[hs + 2L <= n]
  hs <- hs[kind[hs + 2L] == "str"]
  if (length(hs)) {
    txt <- tolower(trimws(sub("[(].*$", "", raw[hs + 2L])))
    hn <- ifelse(
      grepl("^[a-z_][a-z0-9_]*$", txt),
      txt,
      ifelse(grepl("^work[.][a-z_][a-z0-9_]*$", txt), sub("^work[.]", "", txt), NA)
    )
    reads_pos <- c(reads_pos, hs[!is.na(hn)])
    reads_nm <- c(reads_nm, hn[!is.na(hn)])
  }
  # CALL EXECUTE: its code runs after the step
  ce <- which(mode == "data" & v1 == "call" & w2 == "execute")
  if (length(ce)) {
    stops <- c(stops, step_end[ce])
  }
  # PROC options at the depth of the statement
  op <- which(
    is_name &
      tmode == "proc" &
      depth == tdepth0 &
      nk == "op" &
      nv == "=" &
      (val %in%
        c("data", "base", "compare", "cntlin", "cntlout", "dupout") |
        startsWith(val, "out"))
  )
  op <- op[op + 2L <= n]
  op <- op[rstart[op + 2L]]
  if (length(op)) {
    o <- val[op]
    mk <- startsWith(o, "out") |
      o %in% c("cntlout", "dupout") |
      (o == "base" & pname[sid[op]] == "append")
    add_read(op[!mk] + 2L)
    add_made(op[mk] + 2L, tend[op[mk]])
  }
  # PROC SQL
  if (any(mode == "sql")) {
    sq <- which(mode == "sql" & k1 == "name")
    cr <- sq[v1[sq] == "create" & w2[sq] %in% c("table", "view")]
    add_made(s_from[cr] + 2L, s_to[cr])
    rd <- sq[
      (v1[sq] == "insert" & w2[sq] == "into") |
        (v1[sq] %in% c("describe", "alter") & w2[sq] %in% c("table", "view"))
    ]
    add_read(s_from[rd] + 2L)
    up <- sq[v1[sq] == "update"]
    add_read(s_from[up] + 1L)
    # FROM / JOIN, LIKE of CREATE TABLE, and the commas of a FROM list: a
    # comma at a depth whose last key word (in its statement) is FROM or
    # JOIN (a closing parenthesis ends the list of its depth)
    key <- which(
      tmode == "sql" &
        ((is_name & val %in% c("from", "join", ide_sql_stop)) |
          (is_name & val == "like" & v1[sid] == "create") |
          kind == "comma" |
          rp)
    )
    if (length(key)) {
      kk <- ifelse(kind[key] == "comma", ",", ifelse(rp[key], ")", val[key]))
      # the last key word before each key in its statement and depth: a
      # cumulative maximum over the keys sorted by (statement, depth), each
      # group offset above the ones before it
      g <- sid[key] * (max(depth) + 2L) + depth[key]
      o <- order(g)
      gs <- g[o]
      base <- (cumsum(c(TRUE, gs[-1] != gs[-length(gs)])) - 1) * (length(key) + 1)
      x <- ifelse(kk[o] == ",", 0L, o) + base
      last_key <- integer(length(key))
      last_key[o] <- cummax(x) - base
      active <- kk == "," & last_key > 0L
      active[active] <- kk[last_key[active]] %in% c("from", "join")
      tb <- key[kk %in% c("from", "join", "like") | active] + 1L
      tb <- tb[tb <= n]
      tb <- tb[!(val[tb] == "connection" & nv[tb] == "to")]
      add_read(tb[rstart[tb]])
    }
  }

  stop_at <- min(c(stop_at, stops))
  keep <- reads_pos < stop_at
  reads_pos <- reads_pos[keep]
  reads_nm <- reads_nm[keep]
  if (length(made_nm)) {
    o <- order(made_eff)
    first_nm <- made_nm[o]
    first_eff <- made_eff[o]
    keep1 <- !duplicated(first_nm)
    f <- first_eff[keep1][match(reads_nm, first_nm[keep1])]
    keep <- is.na(f) | reads_pos < f
    reads_pos <- reads_pos[keep]
    reads_nm <- reads_nm[keep]
  }
  out <- unique(reads_nm[order(reads_pos)])
  setdiff(out, c("_null_", "_last_", "_data_"))
}

# The SQL words that end a FROM list.
ide_sql_stop <- c("where", "group", "having", "order", "union", "except", "intersect")
