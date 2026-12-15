# Macro processor (plan.md section 3, step 2).
#
# Text-level, like the SAS word scanner feeding the macro processor:
#   * the program text is scanned character by character; `&name` and `%name`
#     triggers are resolved/executed, everything else is copied;
#   * single-quoted text bound for the compiler is opaque, double-quoted text
#     is resolved; `/* */` comments are copied untouched, `%*` comments dropped;
#   * DATALINES data is copied raw;
#   * macro definitions are stored as text and rescanned at every call;
#     %IF / %DO bodies are rescanned when (and each time) they execute.
#
# The macro layer is a pull-style generator of complete steps: compiler-bound
# text accumulates in a "code sink" that cuts it at step boundaries (RUN; /
# QUIT; / the end of a DATALINES block / the next DATA or PROC statement) and
# hands each complete step to the executor *before* scanning continues. So a
# DATA step generated inside a macro body runs before the rest of the body is
# expanded, and CALL SYMPUT(X) results are visible to the macro text after it.

mac_reserved_unsupported <- c(
  "include",
  "goto",
  "return",
  "abort",
  "label",
  "syscall",
  "sysexec",
  "window",
  "display",
  "input",
  "copy",
  "sysrput",
  "syslput",
  "sysget",
  "sysprod",
  "sysmacdelete",
  "verify",
  "compstor",
  "qcmpres",
  "sysmexecdepth",
  "sysmexecname",
  "symdel_all",
  "qsysfunc_"
)

# fmt: skip
mac_builtin_functions <- c(
  "eval", "sysevalf", "str", "nrstr", "quote", "nrquote", "bquote", "nrbquote", "superq", "unquote",
  "upcase", "qupcase", "lowcase", "qlowcase", "scan", "qscan", "substr", "qsubstr", "index",
  "length", "sysfunc", "qsysfunc", "left", "qleft", "trim", "qtrim", "cmpres", "symexist",
  "symglobl", "symlocal", "datatyp", "sysmacexist"
)

# Session ------------------------------------------------------------------

new_macro_session <- function(exec = NULL) {
  ses <- new.env(parent = emptyenv())
  ses$globals <- new.env(parent = emptyenv())
  ses$frames <- list()
  ses$macros <- new.env(parent = emptyenv())
  ses$exec <- exec
  ses$line <- 1L
  # the session start time: options(sasonr.start_time = <POSIXct>) pins it
  # (SYSDATE, SYSDATE9, SYSDAY, SYSTIME), e.g. for a program that branches
  # on &SYSDAY
  now <- getOption("sasonr.start_time") %||% Sys.time()
  if (!inherits(now, "POSIXct") || length(now) != 1L || is.na(now)) {
    rlang::abort(
      "Option `sasonr.start_time` must be one date-time (POSIXct).",
      class = "sasonr_error"
    )
  }
  auto <- list(
    sysdate = toupper(format(now, "%d%b%y")),
    sysdate9 = toupper(format(now, "%d%b%Y")),
    sysday = format(now, "%A"),
    systime = format(now, "%H:%M"),
    sysver = "9.4",
    sysvlong = "9.04.01M7P080520",
    sysscp = "LIN X64",
    sysscpl = "Linux",
    syserr = "0",
    syscc = "0",
    sysrc = "0",
    sysmacroname = "",
    sysindex = "0",
    sysncpu = "1",
    # SYSFILRC before any FILENAME statement
    sysfilrc = "0"
  )
  for (nm in names(auto)) {
    assign(nm, auto[[nm]], envir = ses$globals)
  }
  # automatic variables whose value sasonr does not know (mac_auto_unknown())
  ses$auto_unknown <- list()
  # SYSINFO: procedure-specific; sasonr knows it only after PROC DATASETS
  # (mac_set_sysinfo())
  mac_auto_unknown(ses, "sysinfo", "the start of the session")
  mac_set_last(ses, NULL)
  class(ses) <- c("sasonr_macro_session", class(ses))
  ses
}

# Automatic macro variables ------------------------------------------------------

# SAS 9.4 automatic macro variables (Macro Language: Reference, Fifth Edition,
# Table 12.9 "Automatic Macro Variables", with SYSODSGRAPHICS from the
# dictionary): the read-and-write ones, then the read-only ones.  sasonr keeps
# the values of `mac_auto_implemented`; a reference to any other one fails
# loud, and so does an assignment to any of them (%LET, %DO, INTO, CALL
# SYMPUT, %GLOBAL, %LOCAL, %SYMDEL, a macro parameter) except a %LET of the
# read-and-write SYSCC, SYSRC or SYSFILRC.  SYSPBUFF
# is local to a macro defined with PARMBUFF and an ordinary variable there.
mac_auto_rw <- c(
  "sysbuffr",
  "syscc",
  "syscmd",
  "sysdevic",
  "sysdmg",
  "sysdsn",
  "sysfilrc",
  "syslast",
  "syslckrc",
  "syslibrc",
  "sysmsg",
  "sysparm",
  "syspbuff",
  "sysrc"
)
# fmt: skip
mac_auto_ro <- c(
  "sysaddrbits", "syscharwidth", "sysdatastepphase", "sysdate", "sysdate9", "sysday", "sysencoding",
  "sysendian", "sysenv", "syserr", "syserrortext", "syshostinfolong", "syshostname",
  "sysincludefiledevice", "sysincludefiledir", "sysincludefilefileref", "sysincludefilename",
  "sysindex", "sysinfo", "sysjobid", "syslogapplname", "sysmacroname", "sysmaxlong", "sysmenv",
  "sysncpu", "sysnobs", "sysodsescapechar", "sysodsgraphics", "sysodspath", "sysprinttolist",
  "sysprinttolog", "sysprocessid", "sysprocessmode", "sysprocessname", "sysprocname", "sysscp",
  "sysscpl", "syssite", "syssizeoflong", "syssizeofptr", "syssizeofunicode", "sysstartid",
  "sysstartname", "systcpiphostname", "systime", "systimezone", "systimezoneident",
  "systimezoneoffset", "sysuserid", "sysver", "sysvlong", "sysvlong4", "syswarningtext"
)
mac_auto_implemented <- c(
  "sysdate",
  "sysdate9",
  "sysday",
  "systime",
  "sysver",
  "sysvlong",
  "sysscp",
  "sysscpl",
  "syserr",
  "syscc",
  "sysrc",
  "sysmacroname",
  "sysindex",
  "sysncpu",
  "syslast",
  "sysdsn",
  "sysfilrc",
  "sysinfo"
)
# Macro variables PROC SQL sets that sasonr does not set (SQL Procedure
# User's Guide): a reference fails loud.  SQLOBS and SQLRC are set; before the
# first PROC SQL statement they do not exist.
mac_sql_unset <- c("sqloops", "sqlexitcode", "sqlxrc", "sqlxmsg")

# Run the PROC SQL statements waiting for the query of their run
# (sql_duck_defer.R) before the macro processor does anything: a run spans
# only text without macro triggers, and every access to a symbol table
# (read, write, existence check, deletion, CALL SYMPUT / SYMGET) sees the
# values its statements set.
mac_sql_flush <- function(ses) {
  if (is.function(ses$sql_flush)) {
    ses$sql_flush()
  }
  invisible()
}

# A reference to `name`, which is not in any symbol table (found = FALSE) or
# found in table `e`.
mac_auto_read <- function(ses, name, e = NULL) {
  auto <- name %in% c(mac_auto_rw, mac_auto_ro) && !name %in% c(mac_auto_implemented, "syspbuff")
  # SYSINFO exists only after the procedure that sets it: a program
  # that reads it earlier fails loud, one that reads it after PROC COMPARE does not
  # SYSLIBRC likewise exists only after a LIBNAME statement set it
  if (
    auto &&
      name %in% c("sysinfo", "syslibrc") &&
      exists(name, envir = ses$globals, inherits = FALSE)
  ) {
    auto <- FALSE
  }
  if (auto || name %in% mac_sql_unset) {
    abort_unsupported(
      paste0(
        "the ",
        if (auto) "automatic " else "PROC SQL ",
        "macro variable ",
        toupper(name),
        " (not implemented)"
      ),
      ses$line
    )
  }
  why <- ses$auto_unknown[[name]]
  if (!is.null(why) && (is.null(e) || identical(e, ses$globals))) {
    abort_unsupported(
      paste0("&", toupper(name), " after ", why, " (its value there is not supported)"),
      ses$line
    )
  }
  invisible()
}

# An assignment of `name` (`how`: the statement), see mac_auto_rw.
mac_auto_write <- function(ses, name, how) {
  if (!name %in% c(mac_auto_rw, mac_auto_ro) || name == "syspbuff") {
    return(invisible())
  }
  if (how == "%LET" && name %in% c("syscc", "sysrc", "sysfilrc")) {
    return(invisible())
  }
  abort_unsupported(
    paste0(
      how,
      " of the automatic macro variable ",
      toupper(name),
      if (name %in% mac_auto_ro) " (read-only in SAS)" else " (not implemented)"
    ),
    ses$line
  )
}

# SYSLAST / SYSDSN from `_LAST_` (`name`, a WORK member, or NULL): "WORK." and
# the member name padded to 32, and libref and member name padded to 8 and 32;
# `_NULL_` (SYSDSN: 8 blanks, _NULL_, 26 blanks) before a data set is created
# (Macro Language: Reference).
mac_set_last <- function(ses, name) {
  # a member of a permanent library: the padding of its two-level name in
  # SYSLAST and SYSDSN is not modelled (a reference fails loud)
  if (!is.null(name) && grepl(".", name, fixed = TRUE)) {
    mac_auto_unknown(
      ses,
      c("syslast", "sysdsn"),
      "a step that created a member of a permanent library"
    )
    return(invisible())
  }
  if (is.null(name)) {
    syslast <- "_NULL_"
    sysdsn <- paste0(strrep(" ", 8L), "_NULL_", strrep(" ", 26L))
  } else {
    m <- toupper(name)
    syslast <- sprintf("WORK.%-32s", m)
    sysdsn <- sprintf("%-8s%-32s", "WORK", m)
  }
  assign("syslast", syslast, envir = ses$globals)
  assign("sysdsn", sysdsn, envir = ses$globals)
  ses$auto_unknown[c("syslast", "sysdsn")] <- NULL
  invisible()
}

# SYSINFO after a step that sets it (a PROC DATASETS RUN group without
# ERRORs and without a member it did not find: 0).
mac_set_sysinfo <- function(ses, value) {
  assign("sysinfo", value, envir = ses$globals)
  ses$auto_unknown$sysinfo <- NULL
  invisible()
}

# The value of automatic variables `names` is not known after `why` (a step
# whose effect on them sasonr does not model): a reference fails loud until
# they are set again.
mac_auto_unknown <- function(ses, names, why) {
  for (nm in names) {
    ses$auto_unknown[[nm]] <- why
  }
  invisible()
}

mv_valid_name <- function(name) {
  cp <- utf8ToInt(name)
  length(cp) > 0 && length(cp) <= 32 && is_alpha_cp(cp[1]) && all(is_name_cp(cp))
}

mv_find <- function(ses, name) {
  mac_sql_flush(ses)
  for (k in rev(seq_along(ses$frames))) {
    if (exists(name, envir = ses$frames[[k]]$vars, inherits = FALSE)) return(ses$frames[[k]]$vars)
  }
  if (exists(name, envir = ses$globals, inherits = FALSE)) {
    return(ses$globals)
  }
  NULL
}

mv_get <- function(ses, name) {
  name <- tolower(name)
  if (!is.null(ses$rt_vars)) {
    mv_rt_read(ses, name)
  }
  e <- mv_find(ses, name)
  mac_auto_read(ses, name, e)
  if (is.null(e)) NULL else get(name, envir = e, inherits = FALSE)
}

# sas_translate() (spec 20, D12): the macro variables whose values are known
# only at run time (`ses$rt_vars`, `ses$rt_prefixes` for INTO :name- ranges
# without an end: sql_layout_stmt()).  A read of one of them in the text of
# open code (a reference the macro processor resolves in "code" mode outside
# a macro) marks the chunk (`rt_touch_code`); a read by %PUT changes no text;
# a read by %LET makes the variable set a run-time one too (mp_let()); any
# other read (%IF, %DO, macro functions, inside a macro) marks the program
# from here on (`rt_touch_other`, at `rt_touch_line`).
mv_rt_read <- function(ses, name) {
  pre <- ses$rt_prefixes
  hit <- name %in%
    ses$rt_vars ||
    (length(pre) > 0L &&
      any(startsWith(name, pre) & grepl("^[0-9]+$", substring(name, nchar(pre) + 1L))))
  if (!hit) {
    return(invisible())
  }
  ctx <- ses$rt_ctx %||% ""
  if (ctx == "put") {
    return(invisible())
  }
  if (ctx == "let") {
    ses$rt_let_hit <- TRUE
    return(invisible())
  }
  if (identical(ses$rt_amp_mode, "code") && !length(ses$frames)) {
    ses$rt_touch_code <- TRUE
  } else if (!isTRUE(ses$rt_touch_other)) {
    ses$rt_touch_other <- TRUE
    ses$rt_touch_line <- ses$line
  }
  invisible()
}

mv_current <- function(ses) {
  k <- length(ses$frames)
  if (k == 0) ses$globals else ses$frames[[k]]$vars
}

mv_let <- function(ses, name, value, how = "%LET") {
  name <- tolower(name)
  if (!mv_valid_name(name)) {
    abort_syntax(paste0("Invalid symbolic variable name ", toupper(name)))
  }
  mac_auto_write(ses, name, how)
  e <- mv_find(ses, name) %||% mv_current(ses)
  assign(name, value, envir = e)
  invisible()
}

# CALL SYMPUT / SYMPUTX placement (SAS Macro Language Reference, "Scopes of
# macro variables with CALL SYMPUT"): an existing variable is updated where it
# lives; otherwise it is created in the most local nonempty symbol table.
mv_symput <- function(ses, name, value, scope = NULL) {
  mac_sql_flush(ses)
  name <- tolower(name)
  if (!mv_valid_name(name)) {
    abort_runtime(paste0("Symbolic variable name ", toupper(name), " is invalid"))
  }
  mac_auto_write(ses, name, "CALL SYMPUT")
  scope <- toupper(scope %||% "")
  target <- NULL
  if (scope == "G") {
    target <- ses$globals
  } else if (scope == "L") {
    target <- mv_current(ses)
  } else {
    target <- mv_find(ses, name)
    if (is.null(target)) {
      target <- ses$globals
      for (k in rev(seq_along(ses$frames))) {
        if (length(ls(ses$frames[[k]]$vars, all.names = TRUE)) > 0) {
          target <- ses$frames[[k]]$vars
          break
        }
      }
    }
  }
  assign(name, value, envir = target)
  invisible()
}

mac_put <- function(ses, line) log_macro_put(ses, line)

# A macro-time ERROR that does not stop processing (written to the log).
mac_error_note <- function(msg) {
  rt <- rt_diag()
  if (is.function(rt$on_error)) {
    rt$on_error(msg)
  }
  invisible()
}

# `before_line`: the WARNING comes before the echo of the line being read
# (an unresolved macro call at the start of an open-code statement).
mac_warn <- function(msg, class = "sasonr_macro_warning", before_line = FALSE) {
  rt <- rt_diag()
  if (is.function(rt$on_warn)) {
    if (before_line) rt$on_warn(msg, before_line = TRUE) else rt$on_warn(msg)
  }
  cli::cli_warn(msg, class = class)
}

# Code-point helpers ---------------------------------------------------------

is_alpha_cp <- function(c) (c >= 65L & c <= 90L) | (c >= 97L & c <= 122L) | c == 95L
is_name_cp <- function(c) is_alpha_cp(c) | (c >= 48L & c <= 57L)
is_ws_cp <- function(c) c %in% c(32L, 9L, 10L, 11L, 12L, 13L, 160L)
# `cp` without leading and trailing blanks, tabs, carriage returns and line
# feeds (what trimws() removes from the text)
cp_trim <- function(cp) {
  keep <- which(!cp %in% c(32L, 9L, 13L, 10L))
  if (length(keep)) cp[keep[[1L]]:keep[[length(keep)]]] else integer()
}

# A source: code points plus a cursor (an environment, so it is shared).
mp_src <- function(text, line_of = NULL) {
  src <- new.env(parent = emptyenv())
  src$cp <- utf8ToInt(src_utf8(text))
  src$cp <- src$cp[src$cp != 13L]
  src$n <- length(src$cp)
  src$i <- 1L
  src$line_of <- line_of
  if (isTRUE(line_of)) {
    src$line_of <- cumsum(c(1L, src$cp == 10L))[seq_len(src$n)]
    # the column of each character in its program line (the NOTE places of
    # program text on a line with macro variable references, log_place_check())
    src$col_of <- seq_len(src$n) - c(0L, which(src$cp == 10L))[src$line_of]
  }
  src
}

# For each position of source `src`, the first position from it on whose
# character is in `set` (n + 1: none). Kept with the source for each set: a
# source is scanned by many calls of mp_scan(), each from its own position.
mp_next_in <- function(src, set) {
  set <- sort(unique(as.integer(set)))
  key <- paste(set, collapse = ",")
  memo <- src$next_in
  if (is.null(memo)) {
    memo <- new.env(parent = emptyenv())
    src$next_in <- memo
  }
  hit <- memo[[key]]
  if (is.null(hit)) {
    n <- src$n
    v <- seq_len(n)
    v[!src$cp %in% set] <- n + 1L
    hit <- rev(cummin(rev(v)))
    memo[[key]] <- hit
  }
  hit
}

mp_sub <- function(src, a, b) {
  s <- new.env(parent = emptyenv())
  if (b < a) {
    s$cp <- integer()
  } else {
    s$cp <- src$cp[a:b]
  }
  s$n <- length(s$cp)
  s$i <- 1L
  s$line_of <- if (!is.null(src$line_of) && b >= a) src$line_of[a:b] else NULL
  s$col_of <- if (!is.null(src$col_of) && b >= a) src$col_of[a:b] else NULL
  s
}

src_at <- function(src, k = src$i) if (k >= 1L && k <= src$n) src$cp[k] else -1L
src_text <- function(src, a, b) if (b < a) "" else intToUtf8(src$cp[a:b])
src_skip_ws <- function(src, k = src$i) {
  while (k <= src$n && is_ws_cp(src$cp[k])) {
    k <- k + 1L
  }
  k
}
src_word <- function(src, k) {
  j <- k
  while (j <= src$n && is_name_cp(src$cp[j])) {
    j <- j + 1L
  }
  src_text(src, k, j - 1L)
}
src_line <- function(src, k = src$i) {
  if (is.null(src$line_of) || src$n == 0) {
    return(NULL)
  }
  src$line_of[min(max(k, 1L), src$n)]
}

# Sinks ------------------------------------------------------------------------

str_sink <- function() {
  s <- new.env(parent = emptyenv())
  s$parts <- character()
  s$compiler <- FALSE
  s$add <- function(x, mapped = FALSE, cols = NULL) s$parts[length(s$parts) + 1L] <- x
  s$comment <- s$add
  s
}

sink_text <- function(s) paste(s$parts, collapse = "")

datalines_stmt_words <- c("datalines", "cards", "lines", "datalines4", "cards4", "lines4")

# The compiler-bound sink: tracks statements (outside quotes and comments) and
# cuts complete steps out of the text.
#
# Global statements take effect as soon as they are complete (SAS 9.4 Global
# Statements: Reference describes them as declarative statements that take
# effect when the program statements are compiled), interleaved with macro
# execution: OPTIONS
# MINOPERATOR and OPTIONS SASAUTOS= apply to the macro call that follows them
# with no step boundary in between.  So every statement outside a step (open code)
# is handed to the executor when its semicolon is seen, before the macro
# processor runs the code after it; PROC SQL statements run one by one too.
# Inside a DATA or PROC step sasonr runs the statements with the step, when it
# is complete; an OPTIONS statement of the step is also handed to
# `ses$on_step_options` at its semicolon (engine_step_options(), run.R), which
# keeps the options the macro code after it in the step sees (`ses$step_opts`;
# they apply when the statement is compiled).
code_sink <- function(ses) {
  s <- new.env(parent = emptyenv())
  s$compiler <- TRUE
  # the text not yet handed to the executor (`acc`), kept as pieces combined
  # when it is read (acc_text()) and its length in characters (`acc_n`): an
  # append to one growing string per piece of macro text took time n^2 in the
  # text of a step
  acc_parts <- list()
  s$acc_n <- 0L
  # the number of line breaks in `acc` (resync() reads it after every piece
  # of consumed program text)
  s$acc_nl <- 0L
  # the source of each character of `acc` (spec 09 contract 2): the macro call
  # that generated it (`pcall`, NA: the program) and its place in the text of
  # that call (`poff`), pieces as for `acc`; `ctext`: the text of each call,
  # line breaks as blanks (the new code points of the calls in `ct_parts`, one
  # flat list of pieces with their call ids in `ct_ids`, until the next flush;
  # each call's length in `ct_len`; both keyed by call id in hashed
  # environments: a named list was searched and copied per call, time n^2 in
  # the macro calls of a step; the text of a call is kept as pieces, `parts`,
  # joined when it is read, err_macro_echo())
  pc_parts <- list()
  po_parts <- list()
  # the program column of each character of `acc` that is open-code program
  # text (NA: text a macro generated or a macro variable's value), pieces as
  # for `acc` (log_place_check())
  pl_parts <- list()
  ctext <- new.env(hash = TRUE, parent = emptyenv())
  ct_parts <- list()
  ct_ids <- character()
  ct_len <- new.env(hash = TRUE, parent = emptyenv())
  s$state <- "code"
  s$qchar <- 0L
  s$qret <- "code"
  stmt <- integer()
  s$mp <- list()
  s$stmt_begin <- NA_integer_
  s$stmt_line <- 1L
  # the program line on which the text in `acc` starts (NA: `acc` is empty);
  # every line break in `acc` is a line break of the program
  s$acc_line <- NA_integer_
  s$dl <- FALSE
  s$dl4 <- FALSE
  s$sql <- FALSE
  # after a RUN of PROC DATASETS (before its QUIT or the next step): the
  # procedure is still active and a statement of it starts a new RUN group
  s$dd_run <- FALSE
  s$dd <- FALSE
  # inside such a RUN group (from its first statement to its RUN or QUIT)
  s$dd_cont <- FALSE
  # inside a DATA or PROC step other than PROC SQL (from its DATA / PROC
  # statement to its RUN / QUIT, the end of its data lines or the next step)
  s$step <- FALSE
  ses$step_opts <- NULL

  acc_text <- function() {
    if (length(acc_parts) != 1L) {
      acc_parts <<- list(paste(unlist(acc_parts, use.names = FALSE), collapse = ""))
    }
    acc_parts[[1L]]
  }
  acc_push <- function(text) {
    acc_parts[[length(acc_parts) + 1L]] <<- text
    s$acc_n <- s$acc_n + nchar(text)
    s$acc_nl <- s$acc_nl + mp_count_nl(text)
  }
  ints <- function(parts) unlist(parts, use.names = FALSE) %||% integer()
  # the code points of the calls added since the last flush joined to their text
  ctext_sync <- function() {
    if (length(ct_ids)) {
      by_id <- split(ct_parts, factor(ct_ids, levels = unique(ct_ids)))
      for (id in names(by_id)) {
        env_append(ctext[[id]], "parts", ints(by_id[[id]]))
      }
    }
    ct_parts <<- list()
    ct_ids <<- character()
  }
  flush_upto <- function(p) {
    acc <- acc_text()
    text <- substr(acc, 1L, p)
    rest <- substr(acc, p + 1L, s$acc_n)
    acc_parts <<- list(rest)
    s$acc_n <- nchar(rest)
    nl_text <- mp_count_nl(text)
    s$acc_nl <- s$acc_nl - nl_text
    pcall <- ints(pc_parts)
    poff <- ints(po_parts)
    pcol <- ints(pl_parts)
    keep <- seq_len(min(p, length(pcall)))
    ctext_sync()
    prov <- list(call = pcall[keep], off = poff[keep], col = pcol[keep], ctext = ctext)
    pc_parts <<- list(pcall[-keep])
    po_parts <<- list(poff[-keep])
    pl_parts <<- list(pcol[-keep])
    line <- s$acc_line
    s$acc_line <- if (s$acc_n > 0L) line + nl_text else NA_integer_
    ses$exec_prov <- prov
    if (nzchar(trimws(text))) ses$exec(text, if (is.na(line)) 1L else line)
  }
  step_done <- function() {
    s$step <- FALSE
    ses$step_opts <- NULL
  }

  stmt_end <- function(pos) {
    # trimws() on the code points (its regular expressions cost more than the
    # rest of the statement bookkeeping)
    cp <- utf8ToInt(tolower(intToUtf8(cp_trim(stmt))))
    k <- 1L
    while (k <= length(cp) && is_name_cp(cp[k])) {
      k <- k + 1L
    }
    first <- intToUtf8(cp[seq_len(k - 1L)])
    rest <- intToUtf8(cp_trim(cp[seq_len(length(cp) - k + 1L) + k - 1L]))
    begin <- s$stmt_begin
    stmt <<- integer()
    s$stmt_begin <- NA_integer_
    # (an open-code %PUT right after RUN or QUIT writes its WARNINGs before
    # the echo of its line, mp_put_stmt())
    ses$after_step_end <- FALSE
    if (first %in% c("run", "quit") && rest %in% c("", "cancel")) {
      on.exit(ses$after_step_end <- TRUE, add = TRUE)
      if (first == "quit") {
        s$sql <- FALSE
      }
      # PROC DATASETS: the procedure was active after an earlier RUN; the
      # text ends a RUN group that continues it
      open <- s$dd_run
      cont <- s$dd_cont
      s$dd_cont <- FALSE
      s$dd_run <- first == "run" && s$dd
      if (first == "quit") {
        s$dd <- FALSE
      }
      ses$exec_dd <- list(cont = cont, open = s$dd_run)
      on.exit(ses$exec_dd <- NULL, add = TRUE)
      flush_upto(pos)
      ses$exec_dd <- NULL
      step_done()
      # QUIT after a RUN group: the procedure ends here
      if (open && !cont && is.function(ses$on_dd_end)) {
        ses$on_dd_end(s$stmt_line)
      }
      return(pos)
    } else if (s$dd_run && first %in% dd_run_group_words) {
      # RUN-group processing of PROC DATASETS: after RUN the procedure is
      # still active, so its statement starts a new RUN group, which runs at
      # its RUN (or QUIT) with the options of the PROC DATASETS statement
      shift <- 0L
      if (!is.na(begin) && begin > 1L) {
        flush_upto(begin - 1L)
        shift <- begin - 1L
      }
      s$dd_run <- FALSE
      s$dd_cont <- TRUE
      s$step <- TRUE
      return(shift)
    } else if (first %in% datalines_stmt_words && rest == "" && !s$sql) {
      # data lines that a macro generates stop the DATA step and the macro with
      # an ERROR; that error handling is not implemented
      if (length(ses$frames) > 0L) {
        abort_unsupported(
          paste0(
            "DATALINES or CARDS generated by the macro ",
            toupper(ses$frames[[length(ses$frames)]]$name),
            " (the ERROR that stops the DATA step and the macro)"
          ),
          s$stmt_line
        )
      }
      s$dl <- TRUE
      s$dl4 <- endsWith(first, "4")
    } else if (first %in% c("data", "proc") && !startsWith(rest, "=")) {
      if (s$dd_cont) {
        abort_unsupported(
          "a PROC DATASETS RUN group that the next step ends (without RUN or QUIT)",
          s$stmt_line
        )
      }
      # the next step ends PROC DATASETS, active after a RUN group
      if (s$dd_run && is.function(ses$on_dd_end)) {
        ses$on_dd_end(NA_integer_)
      }
      shift <- 0L
      if (!is.na(begin) && begin > 1L) {
        flush_upto(begin - 1L)
        shift <- begin - 1L
      }
      step_done()
      s$dd <- first == "proc" && first_word(rest) == "datasets"
      s$dd_run <- FALSE
      # PROC SQL executes each statement as soon as it is complete
      s$sql <- first == "proc" && first_word(rest) == "sql"
      if (s$sql) {
        flush_upto(pos - shift)
        return(pos)
      }
      s$step <- TRUE
      return(shift)
    } else if (s$sql) {
      flush_upto(pos)
      return(pos)
    } else if (!s$step && nzchar(first)) {
      # a global statement in open code: executed now (text before it is
      # blank, comments or null statements)
      shift <- 0L
      if (!is.na(begin) && begin > 1L) {
        flush_upto(begin - 1L)
        shift <- begin - 1L
      }
      flush_upto(pos - shift)
      return(pos)
    } else if (
      s$step &&
        first %in% c("options", "option") &&
        is.function(ses$on_step_options) &&
        !substr(rest, 1L, 1L) %in% c("=", "+", "{", "(", "[")
    ) {
      # not an assignment, sum statement or array element named OPTIONS
      # (the same distinction as parse_statement())
      ses$on_step_options(substr(acc_text(), begin, pos), s$stmt_line)
    }
    0L
  }

  # `mapped`: program text whose lines are those of the submission; other
  # text (a macro body, a macro variable's value) is generated at the line of
  # the invocation, so its line breaks are blanks there and do not count as
  # program lines (statement lines, OPTIONS SOURCE / LINESIZE in the echo)
  # the MPRINT line of the text kept for the macro call at `depth`
  mprint_flush <- function(depth) {
    b <- if (depth <= length(s$mp)) s$mp[[depth]]
    if (is.null(b)) {
      return(invisible())
    }
    s$mp[[depth]] <- list(name = b$name, cp = integer())
    txt <- intToUtf8(b$cp)
    if (grepl("\\S", txt) && is.function(ses$on_mprint)) {
      ses$on_mprint(txt, b$name, ses$line)
    }
    invisible()
  }
  s$mprint_end <- function(depth) {
    mprint_flush(depth)
    if (depth <= length(s$mp)) {
      s$mp[[depth]] <- list(name = "", cp = integer())
    }
    invisible()
  }
  s$add <- function(text, mapped = FALSE, cols = NULL) {
    text <- mq_unmask(text)
    if (!nzchar(text)) {
      return(invisible())
    }
    if (s$acc_n == 0L) {
      s$acc_line <- ses$line
    }
    base <- s$acc_n
    nl <- !mapped && !s$dl && grepl("\n", text, fixed = TRUE)
    acc_push(if (nl) gsub("\n", " ", text, fixed = TRUE) else text)
    n_add <- nchar(text)
    fr <- if (!mapped && length(ses$frames)) ses$frames[[length(ses$frames)]]
    if (!is.null(fr$call_id)) {
      id <- as.character(fr$call_id)
      if (is.null(ctext[[id]])) {
        ent <- new.env(parent = emptyenv())
        ent$name <- fr$name
        ent$parts <- list(rep(32L, max(0L, fr$lead %||% 0L)))
        ctext[[id]] <- ent
        ct_len[[id]] <- length(ent$parts[[1L]])
      }
      off0 <- ct_len[[id]]
      cpt <- utf8ToInt(text)
      cpt[cpt == 10L] <- 32L
      # (a flat list: appending to a list nested in another copied the
      # inner list per piece, time n^2 in the pieces of one call)
      np <- length(ct_ids) + 1L
      ct_parts[[np]] <<- cpt
      ct_ids[np] <<- id
      ct_len[[id]] <- off0 + length(cpt)
      pc_parts[[length(pc_parts) + 1L]] <<- rep(fr$call_id, n_add)
      po_parts[[length(po_parts) + 1L]] <<- off0 + seq_len(n_add)
    } else {
      pc_parts[[length(pc_parts) + 1L]] <<- rep(NA_integer_, n_add)
      po_parts[[length(po_parts) + 1L]] <<- rep(NA_integer_, n_add)
    }
    pl_parts[[length(pl_parts) + 1L]] <<- if (length(cols) == n_add) {
      cols
    } else {
      rep(NA_integer_, n_add)
    }
    if (s$dl) {
      return(invisible())
    }
    cps <- utf8ToInt(text)
    cur_line <- ses$line
    # OPTIONS MPRINT: the text a macro generates, kept per macro call until
    # its semicolon or the end of the call (mprint_flush())
    depth <- length(ses$frames)
    mac <- !mapped && depth > 0L
    if (mac) {
      b <- if (depth <= length(s$mp)) s$mp[[depth]]
      if (is.null(b) || !identical(b$name, ses$frames[[depth]]$name)) {
        b <- list(name = ses$frames[[depth]]$name, cp = integer())
      }
      s$mp[[depth]] <- b
    }
    # the characters from `mp_from` on are added to the MPRINT text at the
    # next semicolon or after the loop (one c() per statement, not per
    # character)
    mp_from <- 1L
    # The text is scanned run by run, not character by character: the
    # positions of the characters that change the state (blanks, semicolons,
    # quotes) are found once for the whole text, and the cursors into them
    # only move forward (the per-character loop was most of the time of the
    # macro processor).
    n_cp <- length(cps)
    is_nl <- cps == 10L
    # the program line of each character (mapped text)
    line_at <- if (mapped) cur_line + c(0L, cumsum(is_nl))[seq_len(n_cp)]
    ws <- is_ws_cp(cps)
    pos_nonws <- which(!ws)
    pos_stop <- which(cps == 59L | cps == 34L | cps == 39L)
    pos_semi <- which(cps == 59L)
    pos_dq <- which(cps == 34L)
    pos_sq <- which(cps == 39L)
    pos_nl <- if (nl) which(is_nl) else integer()
    cur <- c(nonws = 1L, stop = 1L, semi = 1L, dq = 1L, sq = 1L, nl = 1L)
    # the first position >= k in `pos` (n_cp + 1 when none)
    nxt <- function(pos, key, k) {
      p <- cur[[key]]
      while (p <= length(pos) && pos[[p]] < k) {
        p <- p + 1L
      }
      cur[[key]] <<- p
      if (p <= length(pos)) pos[[p]] else n_cp + 1L
    }
    push <- function(x) {
      stmt[length(stmt) + seq_along(x)] <<- x
    }
    k <- 1L
    while (k <= n_cp) {
      st <- s$state
      if (st == "code") {
        if (length(stmt) == 0) {
          # blanks before a statement are dropped
          k <- nxt(pos_nonws, "nonws", k)
          if (k > n_cp) {
            break
          }
        } else {
          # a run of the statement up to the next semicolon or quote, its
          # blanks (line breaks included) as single blanks
          j <- nxt(pos_stop, "stop", k)
          if (j > k) {
            run <- cps[k:(j - 1L)]
            run[ws[k:(j - 1L)]] <- 32L
            push(run)
          }
          k <- j
          if (k > n_cp) {
            break
          }
        }
        c <- cps[[k]]
        if (c == 59L) {
          if (mac) {
            s$mp[[depth]]$cp <- c(s$mp[[depth]]$cp, cps[mp_from:k])
            mp_from <- k + 1L
            mprint_flush(depth)
          }
          base <- base - stmt_end(base + k)
        } else if (length(stmt) == 0 && c == 42L) {
          s$state <- "star"
        } else {
          if (length(stmt) == 0) {
            s$stmt_begin <- base + k
            s$stmt_line <- if (mapped) line_at[[k]] else cur_line
          }
          push(c)
          if (c == 34L || c == 39L) {
            s$state <- "q"
            s$qchar <- c
            s$qret <- "code"
          }
        }
        k <- k + 1L
      } else if (st == "q") {
        q <- s$qchar
        j <- if (q == 34L) {
          nxt(pos_dq, "dq", k)
        } else if (q == 39L) {
          nxt(pos_sq, "sq", k)
        } else {
          m <- match(q, cps[k:n_cp])
          if (is.na(m)) n_cp + 1L else k - 1L + m
        }
        last <- min(j, n_cp)
        if (nl && nxt(pos_nl, "nl", k) <= last) {
          abort_unsupported_construct(
            "a line break inside a quoted string in macro-generated text",
            ses$line
          )
        }
        if (s$qret == "code") {
          push(cps[k:last])
        }
        if (j <= n_cp) {
          s$state <- s$qret
        }
        k <- j + 1L
      } else if (st == "star") {
        j <- nxt(pos_semi, "semi", k)
        if (j <= n_cp) {
          s$state <- "code"
        }
        k <- j + 1L
      } else {
        k <- k + 1L
      }
    }
    if (mac && mp_from <= length(cps)) {
      s$mp[[depth]]$cp <- c(s$mp[[depth]]$cp, cps[mp_from:length(cps)])
    }
    invisible()
  }
  # After program text that the macro processor consumed: the text that
  # follows starts on program line `line`.  The line breaks that did not
  # reach `acc` are added; inside a quoted string they would change its
  # value, and `acc` ahead of the program means its lines are not known:
  # both fail loud.
  s$resync <- function(line, in_quote = FALSE) {
    if (is.na(line) || s$acc_n == 0L) {
      return(invisible())
    }
    end <- s$acc_line + s$acc_nl
    if (end > line) {
      abort_unsupported_construct(
        "program text whose line numbers are not known after macro processing",
        line
      )
    }
    if (end < line) {
      if (in_quote) {
        abort_unsupported_construct("a macro reference spanning lines inside a quoted string", line)
      }
      s$add(strrep("\n", line - end), mapped = TRUE)
    }
    invisible()
  }
  s$at_stmt_start <- function() s$state == "code" && length(stmt) == 0 && !s$dl
  s$comment <- function(text) {
    if (s$acc_n == 0L) {
      s$acc_line <- ses$line
    }
    acc_push(text)
    pc_parts[[length(pc_parts) + 1L]] <<- rep(NA_integer_, nchar(text))
    po_parts[[length(po_parts) + 1L]] <<- rep(NA_integer_, nchar(text))
    pl_parts[[length(pl_parts) + 1L]] <<- rep(NA_integer_, nchar(text))
  }
  s$end_datalines <- function() {
    s$dl <- FALSE
    stmt <<- integer()
    s$stmt_begin <- NA_integer_
    flush_upto(s$acc_n)
    step_done()
  }
  s$finish <- function() {
    if (s$dd_cont && nzchar(trimws(acc_text()))) {
      abort_unsupported(
        "a PROC DATASETS RUN group at the end of the program (without RUN or QUIT)",
        s$stmt_line
      )
    }
    if (nzchar(trimws(acc_text()))) {
      flush_upto(s$acc_n)
    }
    step_done()
  }
  s
}

# Scanner ---------------------------------------------------------------------

# Scan `src` from its cursor, resolving macro triggers into `sink`.
#   mode     "code": compiler-bound text, single quotes hide triggers;
#            "macro": macro statement text; single quotes also hide triggers
#            (`%let q='AT&t';` stores `'AT&t'` unresolved);
#            "macro_bq": %BQUOTE / %NRBQUOTE arguments, single quotes only group.
#   stop     list(chars = code points, kw = %keywords, nodepth = TRUE/FALSE):
#            return (without consuming) at a top-level stop character or a
#            `%keyword`; parentheses nest unless `nodepth`.
#   mask_lit mask literal special characters (%STR / %NRSTR arguments).
#   triggers resolve & and % triggers (FALSE for %NRSTR).
#   put_eq   `&=name` is written as NAME=value (%PUT).
# Returns "eof", "char" or "kw"; the cursor is left at the stop token.
mp_scan <- function(
  src,
  ses,
  sink,
  mode = "code",
  stop = NULL,
  mask_lit = FALSE,
  triggers = TRUE,
  put_eq = FALSE
) {
  cp <- src$cp
  n <- src$n
  at <- function(k) if (k >= 1L && k <= n) cp[k] else -1L
  depth <- 0L
  star <- FALSE
  quote <- 0L
  i <- src$i
  lit <- i
  emit_lit <- function(to) {
    if (to >= lit) {
      txt <- intToUtf8(cp[lit:to])
      if (mask_lit) {
        txt <- mq_mask(txt, triggers = !triggers)
      }
      if (!is.null(src$line_of)) {
        ses$line <- src$line_of[lit]
      }
      # (the program columns of open-code text: outside every macro call)
      cols <- if (!is.null(src$col_of) && !length(ses$frames)) src$col_of[lit:to]
      sink$add(txt, mapped = !is.null(src$line_of), cols = cols)
    }
  }
  stop_chars <- stop$chars
  stop_kw <- stop$kw
  nodepth <- isTRUE(stop$nodepth)
  is_trigger <- function(k) {
    c <- cp[k]
    nx <- at(k + 1L)
    if (c == 38L) {
      return(is_alpha_cp(nx) || nx == 38L || (put_eq && nx == 61L && is_alpha_cp(at(k + 2L))))
    }
    c == 37L && is_alpha_cp(nx)
  }

  # the characters that can change the state; any other character only moves
  # the position, so the scan goes from one of them to the next (outside a
  # quoted string, and inside one of each kind)
  next_plain <- mp_next_in(src, c(34L, 37L, 38L, 39L, 40L, 41L, 42L, 47L, 59L, stop_chars))
  next_sq <- NULL
  next_dq <- NULL
  while (i <= n) {
    if (quote == 0L) {
      i <- next_plain[i]
    } else if (quote == 39L) {
      next_sq <- next_sq %||% mp_next_in(src, c(37L, 38L, 39L))
      i <- next_sq[i]
    } else {
      next_dq <- next_dq %||% mp_next_in(src, c(34L, 37L, 38L))
      i <- next_dq[i]
    }
    if (i > n) {
      break
    }
    c <- cp[i]
    # %STR escapes: %( %) %' %" %%
    if (mask_lit && c == 37L && at(i + 1L) %in% c(40L, 41L, 39L, 34L, 37L)) {
      emit_lit(i - 1L)
      sink$add(mq_mask(intToUtf8(cp[i + 1L])))
      i <- i + 2L
      lit <- i
      next
    }
    if (quote != 0L) {
      if (c == quote) {
        quote <- 0L
        i <- i + 1L
        next
      }
      if (triggers && (quote == 34L || mode == "macro_bq") && is_trigger(i)) {
        emit_lit(i - 1L)
        src$i <- i
        mp_trigger(src, ses, sink, mode, in_dq = quote == 34L, put_eq = put_eq)
        mp_consumed(src, ses, sink, i, src$i, in_quote = TRUE)
        i <- src$i
        lit <- i
        next
      }
      i <- i + 1L
      next
    }
    if (!is.null(stop_chars) && c %in% stop_chars && (nodepth || depth == 0L)) {
      emit_lit(i - 1L)
      src$i <- i
      return("char")
    }
    if (c == 40L) {
      depth <- depth + 1L
    } else if (c == 41L) {
      depth <- max(0L, depth - 1L)
    } else if (c == 42L && !star && isTRUE(sink$compiler)) {
      emit_lit(i - 1L)
      lit <- i
      star <- sink$at_stmt_start()
    } else if ((c == 39L || c == 34L) && !star) {
      quote <- c
    } else if (c == 47L && at(i + 1L) == 42L) {
      emit_lit(i - 1L)
      k <- i + 2L
      while (k < n && !(cp[k] == 42L && cp[k + 1L] == 47L)) {
        k <- k + 1L
      }
      if (k >= n) {
        abort_syntax("unterminated /* comment", src_line(src, i))
      }
      if (mode == "code") {
        # the comment starts on its own program line (it does not pass through emit_lit())
        if (!is.null(src$line_of)) {
          ses$line <- src$line_of[i]
        }
        sink$comment(intToUtf8(cp[i:(k + 1L)]))
      }
      i <- k + 2L
      lit <- i
      next
    } else if (c == 37L && at(i + 1L) == 42L) {
      emit_lit(i - 1L)
      i0 <- i
      i <- mp_skip_macro_comment(src, i + 2L)
      mp_consumed(src, ses, sink, i0, i)
      mp_mark_percent(src, ses, i0, i)
      lit <- i
      next
    } else if (c == 59L && isTRUE(sink$compiler)) {
      star <- FALSE
      emit_lit(i)
      i <- i + 1L
      lit <- i
      if (isTRUE(sink$dl)) {
        i <- mp_copy_datalines(src, i, ses, sink)
        lit <- i
      }
      next
    } else if (triggers && (c == 38L || c == 37L) && is_trigger(i)) {
      if (c == 37L && !is.null(stop_kw)) {
        w <- tolower(src_word(src, i + 1L))
        if (w %in% stop_kw) {
          emit_lit(i - 1L)
          src$i <- i
          return("kw")
        }
      }
      emit_lit(i - 1L)
      src$i <- i
      mp_trigger(src, ses, sink, mode, in_dq = FALSE, put_eq = put_eq)
      mp_consumed(src, ses, sink, i, src$i)
      i <- src$i
      lit <- i
      next
    }
    i <- i + 1L
  }
  emit_lit(n)
  src$i <- n + 1L
  "eof"
}

# `%* ... ;` comment starting after `%*`; quotes inside are honoured, and an
# unmatched one swallows the rest of the text.
# Program text from position `i0` up to `i1` (excluded) that the macro
# processor consumed (a trigger, a macro comment): its lines are
# macro-affected (macro_lines_get(); the echo and the NOTE places of those
# lines are not implemented, log_macro_line()), and the sink is brought to the
# program line of the text that follows (`in_quote`: inside a quoted
# string), so the program lines after it keep their numbers.
mp_consumed <- function(src, ses, sink, i0, i1, in_quote = FALSE) {
  # text the macro processor passed on unchanged (an unresolved macro call)
  if (isTRUE(src$unchanged)) {
    src$unchanged <- FALSE
    return(invisible())
  }
  if (is.null(src$line_of) || i1 <= i0) {
    return(invisible())
  }
  last <- min(i1 - 1L, src$n)
  macro_lines_mark(ses, src$line_of[i0], src$line_of[last])
  if (is.function(sink$resync) && i1 <= src$n) {
    sink$resync(src$line_of[i1], in_quote)
  }
  invisible()
}

mp_count_nl <- function(x) sum(utf8ToInt(x) == 10L)

# The program lines of program text from `i0` up to `i1` (excluded) that a
# macro call, statement or comment consumed (not only macro variable
# references): their NOTE places keep failing loud (log_place_check()).  The
# line ranges are kept as pieces (`ses$pct_parts`), combined when read.
mp_mark_percent <- function(src, ses, i0, i1) {
  if (!is.null(src$line_of) && i0 <= src$n) {
    last <- max(i0, min(i1 - 1L, src$n))
    env_append(ses, "pct_parts", c(src$line_of[i0], src$line_of[last]))
  }
  invisible()
}

mp_skip_macro_comment <- function(src, k) {
  while (k <= src$n) {
    c <- src$cp[k]
    if (c == 39L || c == 34L) {
      j <- k + 1L
      while (j <= src$n && src$cp[j] != c) {
        j <- j + 1L
      }
      if (j > src$n) {
        cli::cli_warn(
          c(
            "Unmatched quote inside a %* macro comment.",
            "i" = "The rest of the program is swallowed."
          ),
          class = "sasonr_unmatched_quote_in_comment"
        )
        return(src$n + 1L)
      }
      k <- j + 1L
      next
    }
    if (c == 59L) {
      return(k + 1L)
    }
    k <- k + 1L
  }
  src$n + 1L
}

# Copy DATALINES data raw, from just after the `;` of the DATALINES statement.
mp_copy_datalines <- function(src, i, ses, sink) {
  n <- src$n
  four <- sink$dl4
  mapped <- !is.null(src$line_of)
  # The data lines go to the sink in one piece: adding them one by one grows
  # the sink's text and position maps once per line (quadratic in the number
  # of lines). A line is added on its own while the sink's text is empty (the
  # sink then takes the current line as the line of its text).
  pending <- vector("list", 64L)
  n_pending <- 0L
  flush <- function() {
    if (n_pending > 0L) {
      text <- paste(unlist(pending[seq_len(n_pending)], use.names = FALSE), collapse = "")
      n_pending <<- 0L
      sink$add(text, mapped = mapped)
    }
    invisible()
  }
  add <- function(text) {
    if (sink$acc_n == 0L) {
      flush()
      sink$add(text, mapped = mapped)
      return(invisible())
    }
    n_pending <<- n_pending + 1L
    if (n_pending > length(pending)) {
      length(pending) <<- 2L * length(pending)
    }
    pending[[n_pending]] <<- text
    invisible()
  }
  e <- i
  while (e <= n && src$cp[e] != 10L) {
    e <- e + 1L
  }
  # (the last line of the text may have no line break: up to its end)
  sink$add(src_text(src, i, min(e, n)), mapped = mapped)
  i <- e + 1L
  while (i <= n) {
    e <- i
    while (e <= n && src$cp[e] != 10L) {
      e <- e + 1L
    }
    line_cp <- if (e > i) src$cp[i:(e - 1L)] else integer()
    if (four) {
      if (length(line_cp) >= 4L && all(line_cp[1:4] == 59L)) {
        flush()
        sink$add(src_text(src, i, i + 3L), mapped = mapped)
        sink$end_datalines()
        return(i + 4L)
      }
    } else {
      nb <- which(!is_ws_cp(line_cp))
      if (length(nb) > 0 && line_cp[nb[1]] == 59L) {
        flush()
        sink$add(src_text(src, i, i + nb[1] - 1L), mapped = mapped)
        sink$end_datalines()
        return(i + nb[1])
      }
    }
    if (mapped) {
      ses$line <- src$line_of[i]
    }
    add(src_text(src, i, min(e, n)))
    i <- e + 1L
  }
  flush()
  sink$end_datalines()
  n + 1L
}

mp_scan_text <- function(src, ses, stop = NULL, mode = "macro", ...) {
  s <- str_sink()
  reason <- mp_scan(src, ses, s, mode = mode, stop = stop, ...)
  list(text = sink_text(s), reason = reason)
}

mp_resolve <- function(text, ses, mode = "macro") {
  if (!grepl("[&%]", text)) {
    return(text)
  }
  mp_scan_text(mp_src(text), ses, mode = mode)$text
}

# Triggers ----------------------------------------------------------------------

mp_trigger <- function(src, ses, sink, mode, in_dq, put_eq) {
  mac_sql_flush(ses)
  # the text a trigger in the program generates is at the trigger's line,
  # which is macro-affected from now on (the rest of the lines it spans:
  # mp_consumed())
  was <- length(ses$ml_undo)
  if (!is.null(src$line_of)) {
    ses$line <- src$line_of[src$i]
    macro_lines_mark(ses, ses$line, ses$line)
  }
  if (src$cp[src$i] == 38L) {
    return(mp_amp(src, ses, sink, mode, put_eq))
  }
  i0 <- src$i
  k <- src$i + 1L
  name <- src_word(src, k)
  src$i <- k + nchar(name)
  # an open-code %IF-%THEN-%DO leaves the program columns of the text on
  # its lines (measured; the macro calls and statements in its blocks mark
  # their own lines)
  open_if <- tolower(name) == "if" && !length(ses$frames)
  mp_percent(tolower(name), name, src, ses, sink, mode, in_dq)
  if (!open_if) {
    mp_mark_percent(src, ses, i0, src$i)
  }
  # a call passed on unchanged leaves its line as it is
  if (isTRUE(src$unchanged)) {
    macro_lines_undo(ses, was)
  }
  invisible()
}

# `&...` reference run: (&+ name .?)+ resolved in passes; `&&` -> `&`.
mp_amp <- function(src, ses, sink, mode, put_eq) {
  i <- src$i
  cp <- src$cp
  n <- src$n
  if (put_eq && src_at(src, i + 1L) == 61L) {
    if (isTRUE(ses$symbolgen)) {
      abort_unsupported("OPTIONS SYMBOLGEN with a &=name reference in %PUT")
    }
    name <- src_word(src, i + 2L)
    src$i <- i + 2L + nchar(name)
    v <- mv_get(ses, name)
    if (is.null(v)) {
      mac_warn(paste0("Apparent symbolic reference ", toupper(name), " not resolved."))
      v <- paste0("&", name)
    }
    sink$add(paste0(toupper(name), "=", v))
    return(invisible())
  }
  j <- i
  repeat {
    a <- j
    while (j <= n && cp[j] == 38L) {
      j <- j + 1L
    }
    if (j > n || !is_alpha_cp(cp[j])) {
      j <- a
      break
    }
    while (j <= n && is_name_cp(cp[j])) {
      j <- j + 1L
    }
    if (j <= n && cp[j] == 46L) {
      j <- j + 1L
    }
    if (j > n || cp[j] != 38L) break
  }
  if (j == i) {
    # `&&` not followed by a name: plain text
    while (j <= n && cp[j] == 38L) {
      j <- j + 1L
    }
    sink$add(src_text(src, i, j - 1L))
    src$i <- j
    return(invisible())
  }
  run <- src_text(src, i, j - 1L)
  src$i <- j
  if (!is.null(ses$rt_vars)) {
    ses$rt_amp_mode <- mode
    on.exit(ses$rt_amp_mode <- NULL, add = TRUE)
  }
  val <- mp_resolve_amp_run(run, ses)
  if (grepl("%[A-Za-z_]", val)) {
    mp_scan(mp_src(val), ses, sink, mode = mode)
  } else {
    sink$add(val)
  }
  invisible()
}

mp_resolve_amp_run <- function(text, ses) {
  for (pass in 1:100) {
    cp <- utf8ToInt(text)
    n <- length(cp)
    out <- character()
    k <- 1L
    changed <- FALSE
    unresolved <- character()
    while (k <= n) {
      c <- cp[k]
      if (c == 38L && k < n && cp[k + 1L] == 38L) {
        if (isTRUE(ses$symbolgen)) {
          abort_unsupported("OPTIONS SYMBOLGEN with a && reference")
        }
        out[length(out) + 1L] <- "&"
        k <- k + 2L
        changed <- TRUE
        next
      }
      if (c == 38L && k < n && is_alpha_cp(cp[k + 1L])) {
        j <- k + 1L
        while (j <= n && is_name_cp(cp[j])) {
          j <- j + 1L
        }
        name <- intToUtf8(cp[(k + 1L):(j - 1L)])
        dot <- j <= n && cp[j] == 46L
        v <- mv_get(ses, name)
        if (is.null(v)) {
          unresolved <- c(unresolved, name)
          out[length(out) + 1L] <- intToUtf8(cp[k:(j - 1L + dot)])
        } else {
          mac_symbolgen(ses, name, v)
          out[length(out) + 1L] <- v
          changed <- TRUE
        }
        k <- j + dot
        next
      }
      out[length(out) + 1L] <- intToUtf8(c)
      k <- k + 1L
    }
    new <- paste(out, collapse = "")
    if (!changed || !grepl("&[A-Za-z_&]", new)) {
      for (u in unique(unresolved)) {
        mac_warn(
          paste0("Apparent symbolic reference ", toupper(u), " not resolved."),
          before_line = isTRUE(ses$warn_before_line)
        )
      }
      return(new)
    }
    text <- new
  }
  abort_runtime("macro variable references nest more than 100 levels deep")
}

# The leading SAS name of a (lower-case, trimmed) statement remainder.
# The statements of PROC DATASETS (RUN-group processing).
dd_run_group_words <- c(
  "age",
  "append",
  "attrib",
  "audit",
  "change",
  "contents",
  "copy",
  "delete",
  "exchange",
  "exclude",
  "format",
  "ic",
  "index",
  "informat",
  "label",
  "modify",
  "rename",
  "repair",
  "save",
  "select"
)

first_word <- function(txt) {
  cp <- utf8ToInt(txt)
  k <- 1L
  while (k <= length(cp) && is_name_cp(cp[k])) {
    k <- k + 1L
  }
  substr(txt, 1L, k - 1L)
}
