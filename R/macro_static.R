# Static macro summaries for spec 30 step D (rung selection and interleaving).
#
# Pure functions over macro definition records (`def$body` text, `def$params`
# list of list(name, keyword, default), `def$name`). No session execution and
# no R recursion: nested macro call graphs are merged with an explicit
# post-order stack and local summaries are cached per macro record identity.

# Common SAS automatic macro variables that do not read a caller's variable.
macro_static_auto_names <- c(
  "sysdate",
  "sysdate9",
  "systime",
  "sysday",
  "syserr",
  "syscc",
  "sqlobs",
  "sqlrc",
  "sysindex",
  "sysmexecdepth",
  "sysmexecname",
  "sysuserid",
  "sysver",
  "sysmodel",
  "sysprocessid",
  "syspbuff",
  "syslast",
  "sysfilrc",
  "sysprocname"
)

# Strip leading ampersands and take the leading name (handles "&n." and the
# fixed prefix of indirect "&&name&i").
macro_static_var_name <- function(v) {
  v <- sub("^&+", "", v)
  m <- regexpr("[A-Za-z_][A-Za-z0-9_]*", v, perl = TRUE)
  if (m < 0L) {
    return("")
  }
  tolower(substr(v, m, m + attr(m, "match.length") - 1L))
}

# Blank out /* */ comments (line breaks preserved) so regex matches see real
# code positions; quoted strings stay intact for CALL SYMPUT ('name').
macro_static_mask_comments <- function(text) {
  m <- gregexpr("/\\*.*?\\*/", text, perl = TRUE)[[1L]]
  if (m[1L] > 0L) {
    ml <- attr(m, "match.length")
    for (k in rev(seq_along(m))) {
      st <- m[k]
      en <- st + ml[k] - 1L
      seg <- substr(text, st, en)
      substr(text, st, en) <- gsub("[^\n]", " ", seg)
    }
  }
  text
}

# Literal target names of CALL SYMPUT/SYMPUTX('name', ...) and SQL INTO :name
# plus match character positions and a non-literal target flag.
macro_static_step_writes <- function(body) {
  clean <- macro_static_mask_comments(body)
  sy_re <- "(?i)CALL\\s+SYMPUTX?[[:space:]]*\\([[:space:]]*(['\"])([A-Za-z_][A-Za-z0-9_]*)\\1"
  all_sy_re <- "(?i)CALL\\s+SYMPUTX?[[:space:]]*\\("
  in_re <- "(?i)INTO[[:space:]]+:([A-Za-z_][A-Za-z0-9_]*)"
  all_in_re <- "(?i)INTO[[:space:]]+:"

  grab_names <- function(rx, group_idx) {
    gm <- gregexpr(rx, clean, perl = TRUE)[[1L]]
    if (gm[1L] < 0L) {
      return(list(pos = integer(), names = character()))
    }
    n_gm <- length(gm)
    pos <- integer(n_gm)
    buf <- vector("list", n_gm)
    n_ok <- 0L
    for (k in seq_len(n_gm)) {
      rm <- regexec(
        rx,
        substr(clean, gm[k], min(nchar(clean, type = "chars"), gm[k] + 120L)),
        perl = TRUE
      )[[1L]]
      rl <- attr(rm, "match.length")
      if (length(rm) >= group_idx && rm[group_idx] > 0L) {
        n_ok <- n_ok + 1L
        pos[n_ok] <- as.integer(gm[k])
        buf[n_ok] <- substr(
          substr(clean, gm[k], min(nchar(clean, type = "chars"), gm[k] + 120L)),
          rm[group_idx],
          rm[group_idx] + rl[group_idx] - 1L
        )
      }
    }
    length(pos) <- n_ok
    length(buf) <- n_ok
    list(
      pos = pos,
      names = unique(unlist(buf, use.names = FALSE))
    )
  }

  sy <- grab_names(sy_re, 3L)
  in_w <- grab_names(in_re, 2L)
  gm_sy_all <- gregexpr(all_sy_re, clean, perl = TRUE)[[1L]]
  gm_in_all <- gregexpr(all_in_re, clean, perl = TRUE)[[1L]]
  n_sy_all <- if (gm_sy_all[1L] < 0L) 0L else length(gm_sy_all)
  n_in_all <- if (gm_in_all[1L] < 0L) 0L else length(gm_in_all)

  list(
    pos = as.integer(c(sy$pos, in_w$pos)),
    names = unique(c(sy$names, in_w$names)),
    dynamic = (n_sy_all > length(sy$pos)) || (n_in_all > length(in_w$pos))
  )
}

# Local (non-transitive) summary of one macro definition.
macro_static_local <- function(def, known_names) {
  body <- def$body %||% ""
  params <- if (length(def$params)) {
    vapply(def$params, function(p) p$name, "")
  } else {
    character()
  }
  toks <- tryCatch(sas_lex(body), error = function(e) NULL)

  macro_kw <- c(
    "let",
    "put",
    "if",
    "then",
    "else",
    "do",
    "end",
    "to",
    "by",
    "while",
    "until",
    "global",
    "local",
    "symdel",
    "symglobl",
    "symlocal",
    "goto",
    "return",
    "abort",
    "include",
    "sysmacdelete",
    "display",
    "window",
    "input",
    "keydef",
    "copy",
    "annomac",
    "run",
    "syscall",
    "syslput",
    "sysrput",
    "macro",
    "mend"
  )

  mnames <- character()
  let_targets <- character()
  local_decl <- character()
  amp_raw <- character()
  calls <- character()
  has_if_do <- FALSE
  has_macro_fn <- FALSE
  has_let <- FALSE
  has_steps <- FALSE
  tok_pos <- numeric()

  if (!is.null(toks) && nrow(toks) > 0L) {
    n <- nrow(toks)
    is_mac <- toks$type == "macro"
    mnames <- if (any(is_mac)) sub("^%", "", tolower(toks$value[is_mac])) else character()
    has_if_do <- any(mnames %in% c("if", "then", "else", "do", "while", "until"))
    has_let <- "let" %in% mnames
    has_macro_fn <- any(mnames %in% mac_builtin_functions)
    calls <- unique(intersect(mnames, setdiff(known_names, macro_kw)))
    is_name <- toks$type == "name"
    tvals <- tolower(toks$value)
    has_steps <- any(is_name & tvals %in% c("data", "proc"))
    amp_raw <- toks$value[toks$type == "macro_var"]

    lines_vec <- strsplit(body, "\n", fixed = TRUE)[[1L]]
    line_starts <- cumsum(c(1L, nchar(lines_vec, type = "chars") + 1L))
    tl <- pmin(length(line_starts), toks$line)
    tok_pos <- line_starts[tl] + toks$col

    # %LET target: the first name token after the %let token
    let_idx <- which(is_mac & toks$value %in% c("%let", "%LET"))
    if (!length(let_idx)) {}
    let_targets <- character(length(let_idx))
    n_lt <- 0L
    for (k in seq_along(let_idx)) {
      i <- let_idx[k]
      lim <- min(n, i + 8L)
      for (j in seq.int(i + 1L, lim)) {
        if (identical(toks$type[j], "semi")) {
          break
        }
        if (identical(toks$type[j], "name")) {
          n_lt <- n_lt + 1L
          let_targets[n_lt] <- tolower(toks$value[j])
          break
        }
      }
    }
    length(let_targets) <- n_lt
    let_targets <- unique(let_targets)

    # %LOCAL names: name tokens between %local and the next semicolon
    loc_idx <- which(is_mac & sub("^%", "", tolower(toks$value)) == "local")
    loc_parts <- vector("list", length(loc_idx))
    for (k in seq_along(loc_idx)) {
      i <- loc_idx[k]
      buf <- character(n - i + 1L)
      cnt <- 0L
      if (i < n) {
        for (j in seq.int(i + 1L, n)) {
          if (identical(toks$type[j], "semi")) {
            break
          }
          if (identical(toks$type[j], "name")) {
            cnt <- cnt + 1L
            buf[cnt] <- tolower(toks$value[j])
          }
        }
      }
      length(buf) <- cnt
      loc_parts[k] <- list(buf)
    }
    local_decl <- unique(unlist(loc_parts, use.names = FALSE))
  }

  local_names <- unique(c(params, local_decl))
  amp_names <- unique(vapply(amp_raw, macro_static_var_name, "", USE.NAMES = FALSE))
  amp_names <- amp_names[nzchar(amp_names)]
  free_reads <- setdiff(amp_names, unique(c(local_names, macro_static_auto_names)))
  free_writes <- setdiff(unique(let_targets), local_names)
  has_indirect <- any(startsWith(amp_raw, "&&"))
  calls <- unique(calls)

  w <- macro_static_step_writes(body)
  interleave_local <- FALSE
  if (length(w$pos) || isTRUE(w$dynamic)) {
    mv <- which(toks$type == "macro_var")
    if (length(mv)) {
      after_w <- tok_pos[mv] > max(w$pos)
      mv_names <- vapply(toks$value[mv], macro_static_var_name, "", USE.NAMES = FALSE)
      if (any(w$names %in% mv_names[after_w])) {
        # a written variable is read in macro text after a step write
        interleave_local <- any(mv_names[after_w] %in% w$names)
      } else if (isTRUE(w$dynamic) && any(has_if_do || length(mv[after_w]) > 0L)) {
        # non-literal CALL SYMPUT target with later macro logic
        interleave_local <- TRUE
      }
    }
  }

  list(
    name = tolower(def$name %||% ""),
    params = unique(params),
    local_names = local_names,
    free_reads = free_reads,
    free_writes = free_writes,
    calls = calls,
    n_macro_tokens = length(mnames),
    has_if_do = has_if_do,
    has_macro_fn = has_macro_fn,
    has_let = has_let,
    has_indirect = has_indirect,
    has_steps = has_steps,
    step_written = w$names,
    symput_dynamic = isTRUE(w$dynamic),
    interleave_local = interleave_local,
    interleave = interleave_local
  )
}

# Cached local summary per macro name, validated by definition object address
# (redefining a macro creates a new record so its summary refreshes).
macro_static_local_cached <- function(def, ses) {
  cc <- mac_cache()
  if (is.null(cc$macro_static_locals)) {
    cc$macro_static_locals <- new.env(parent = emptyenv(), hash = TRUE)
  }
  nm <- tolower(def$name)
  addr <- rlang::obj_address(def)
  hit <- get0(nm, envir = cc$macro_static_locals, inherits = FALSE)
  if (!is.null(hit) && identical(hit$addr, addr)) {
    return(hit$value)
  }
  val <- macro_static_local(def, ls(ses$macros, all.names = TRUE))
  cc$macro_static_locals[[nm]] <- list(addr = addr, value = val)
  cc$macro_static_version <- (cc$macro_static_version %||% 0L) + 1L
  val
}

# Transitive summaries for all macros in `macros_env` via explicit-stack
# post-order DFS (linear in nodes + edges; cycles terminate cleanly).
macro_static_all <- function(macros_env, ses = NULL) {
  all_names <- sort(ls(macros_env, all.names = TRUE), method = "radix")
  n_all <- length(all_names)
  locs <- vector("list", n_all)
  names(locs) <- all_names
  for (i in seq_len(n_all)) {
    def <- macros_env[[all_names[i]]]
    locs[[i]] <- if (is.null(ses)) {
      macro_static_local(def, all_names)
    } else {
      macro_static_local_cached(def, ses)
    }
  }

  out_env <- new.env(parent = emptyenv(), hash = TRUE)
  state <- new.env(parent = emptyenv(), hash = TRUE)
  for (nm in all_names) {
    assign(nm, 0L, envir = state)
  }

  for (root in all_names) {
    if (get0(root, envir = state, inherits = FALSE) != 0L) {
      next
    }
    stack <- vector("list", 64L)
    top <- 1L
    stack[1L] <- list(list(name = root, i = 1L))
    assign(root, 1L, envir = state)
    while (top > 0L) {
      fr <- stack[[top]]
      ch <- locs[[fr$name]]$calls
      if (fr$i > length(ch)) {
        m <- locs[[fr$name]]
        sub_s <- lapply(ch, function(cn) get0(cn, envir = out_env, inherits = FALSE))
        ok_s <- sub_s[!vapply(sub_s, is.null, logical(1))]
        cr <- unlist(lapply(ok_s, `[[`, "free_reads"), use.names = FALSE)
        cw <- unlist(lapply(ok_s, `[[`, "free_writes"), use.names = FALSE)
        iv <- isTRUE(m$interleave_local) ||
          any(vapply(ok_s, function(s) isTRUE(s$interleave), logical(1)))
        m$free_reads <- unique(c(m$free_reads, cr))
        m$free_writes <- unique(c(m$free_writes, cw))
        swc <- unlist(lapply(ok_s, `[[`, "step_written"), use.names = FALSE)
        m$step_written <- unique(c(m$step_written %||% character(), swc))
        m$symput_dynamic <- isTRUE(m$symput_dynamic) ||
          any(vapply(ok_s, function(s) isTRUE(s$symput_dynamic), logical(1L)))
        m$interleave <- iv
        out_env[[fr$name]] <- m
        assign(fr$name, 2L, envir = state)
        stack[top] <- list(NULL)
        top <- top - 1L
        next
      }
      k <- fr$i
      fr$i <- k + 1L
      stack[top] <- list(fr)
      cn <- ch[[k]]
      st <- get0(cn, envir = state, inherits = FALSE)
      if (is.null(st) || st == 0L) {
        assign(cn, 1L, envir = state)
        if (top == length(stack)) {
          length(stack) <- 2L * top
        }
        top <- top + 1L
        stack[top] <- list(list(name = cn, i = 1L))
      }
    }
  }

  out <- lapply(all_names, function(nm) out_env[[nm]])
  names(out) <- all_names
  out
}

macro_static_all_cached <- function(ses) {
  cc <- mac_cache()
  ver <- cc$macro_static_version %||% 0L
  cache <- cc$macro_static_all_cache
  if (!is.null(cache) && identical(cache$version, ver)) {
    return(cache$value)
  }
  val <- macro_static_all(ses$macros, ses = ses)
  cc$macro_static_all_cache <- list(version = ver, value = val)
  val
}

macro_interleave_why_text <- function() {
  "an interleaved macro call expanded at run time on the session"
}

# Attach rung / rung-5 reason codes as metadata fields on a script step
# object (never written into the R code text).
script_rung_meta <- function(node, rung, reason = NULL, detail = NULL) {
  node$macro_rung <- rung
  if (!is.null(reason)) {
    node$rung5_reason <- reason
  }
  if (!is.null(detail)) {
    node$macro_rung_reason <- detail
  }
  node
}

# Pure snapshot of macro definitions (name, params, body, parmbuff) so script IR
# generation never reads mutable session macro state later.
script_macro_defs_snapshot <- function(macro_state) {
  env_m <- macro_state$macros
  if (is.null(env_m)) {
    return(list())
  }
  nms <- sort(ls(env_m, all.names = TRUE), method = "radix")
  out <- lapply(nms, function(nm) {
    d <- env_m[[nm]]
    list(
      name = nm,
      params = d$params,
      body = d$body,
      parmbuff = isTRUE(d$parmbuff)
    )
  })
  names(out) <- nms
  out
}
