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
  "syscall",
  "sysexec",
  "window",
  "display",
  "input",
  "copy",
  "sysrput",
  "syslput",
  "sysprod",
  "compstor",
  "symdel_all",
  "qsysfunc_"
)

# fmt: skip
mac_builtin_functions <- c(
  "eval", "sysevalf", "str", "nrstr", "quote", "nrquote", "bquote", "nrbquote", "superq", "unquote",
  "upcase", "qupcase", "lowcase", "qlowcase", "scan", "qscan", "substr", "qsubstr", "index",
  "length", "sysfunc", "qsysfunc", "left", "qleft", "trim", "qtrim", "cmpres", "qcmpres",
  "symexist", "symglobl", "symlocal", "datatyp", "sysmacexist", "verify", "sysget",
  "sysmexecdepth", "sysmexecname"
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
      if (name %in% mac_auto_ro) " (read-only in sasonr)" else " (not implemented)"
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
# without an end: sql_layout_adapter()).  A read of one of them in the text of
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

# sas_translate() (spec 20, D12/Q3): a reference `&name` (or `&name.`) to a
# macro variable known only at run time, in the text of open code, is passed
# on as a probe, recorded in `ses$rt_probes` with the variable's name:
# outside a quoted string a numeric constant that no program writes
# (7.nnnnnne-301), inside a double-quoted string a marker (rt_probe_str()).
# The chunk that holds it is translated when every probe can become a
# run-time read of the value in the R code (script_rt_probe.R); else the
# chunk is kept as SAS text as before.  TRUE: the reference was passed on.
mv_rt_probe <- function(ses, sink, run, mode, in_dq) {
  if (
    !identical(mode, "code") ||
      length(ses$frames) ||
      nzchar(ses$rt_ctx %||% "") ||
      !grepl("^&[A-Za-z_][A-Za-z0-9_]*[.]?$", run)
  ) {
    return(FALSE)
  }
  name <- tolower(sub("[.]$", "", substring(run, 2L)))
  pre <- ses$rt_prefixes
  hit <- name %in%
    ses$rt_vars ||
    (length(pre) > 0L &&
      any(startsWith(name, pre) & grepl("^[0-9]+$", substring(name, nchar(pre) + 1L))))
  k <- (ses$rt_probe_n %||% 0L) + 1L
  if (!hit || k > 999999L) {
    return(FALSE)
  }
  text <- if (isTRUE(in_dq)) rt_probe_str(k) else sprintf("7.%06de-301", k)
  ses$rt_probe_n <- k
  ses$rt_probes <- c(ses$rt_probes, stats::setNames(name, text))
  sink$add(text)
  TRUE
}

# The marker of probe `k` in a double-quoted string: control characters
# around "Mv" and the number (a change of case or of the characters shows),
# then 4000 blanks, so that a length taken from the string (a new
# variable's length, a function's result) shows as one of 4000 or more.
rt_probe_str <- function(k) paste0("\001Mv", k, "\002", strrep(" ", 4000L))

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
  if (identical(e, ses$globals)) {
    # (a value from INTO: is set again when the script runs the step)
    if (!identical(how, "INTO")) {
      mac_global_touch(ses, name)
    }
  }
  invisible()
}

# The macro processor changed global macro variable `name` (%LET, %GLOBAL,
# %SYMDEL; called after the change): the engine records it for the script
# (script_macro_write()).
mac_global_touch <- function(ses, name) {
  if (is.function(ses$on_global_write)) {
    ses$on_global_write(name)
  }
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
        # a macro with a computed %GOTO counts as nonempty
        if (
          length(ls(ses$frames[[k]]$vars, all.names = TRUE)) > 0 ||
            isTRUE(ses$frames[[k]]$computed_goto)
        ) {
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
  if (isTRUE(rt$defer_warn)) {
    env_append(rt, "deferred_warns", msg)
  } else if (is.function(rt$on_warn)) {
    if (before_line) rt$on_warn(msg, before_line = TRUE) else rt$on_warn(msg)
  }
  cli::cli_warn(msg, class = class)
}

# %GOTO / %RETURN / %ABORT stop the current scan from anywhere in the macro
# body (a nested %DO block or %IF action included); mp_call() catches them and
# continues after the label, or ends the macro.  A plain condition object is
# signalled: rlang::abort() would capture the whole call stack on every jump,
# which is quadratic in a macro loop.
mac_jump <- function(kind, ...) {
  cond <- structure(
    c(list(message = paste0("macro ", kind), call = NULL), list(...)),
    class = c(paste0("sasonr_macro_", kind), "sasonr_macro_jump", "error", "condition")
  )
  stop(cond)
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
      # (the definition offsets in the macro-place text of the body: the NOTE
      # places of macro-generated text, 5.1)
      moff <- NULL
      if (
        !is.null(src$mframe) &&
          length(ses$frames) &&
          identical(src$mframe, ses$frames[[length(ses$frames)]])
      ) {
        moff <- src$mframe$mTmap[lit:to]
      }
      sink$add(txt, mapped = !is.null(src$line_of), cols = cols, moff = moff)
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
    } else if (!star && c == 37L && at(i + 1L) == 42L) {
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
    } else if (triggers && !star && (c == 38L || c == 37L) && is_trigger(i)) {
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
# The lines are found in windows of the code points (doubling in size, so a
# block costs time proportional to its length), the end line by vectors. The
# data lines go to the sink in one piece: adding them one by one grows the
# sink's text and position maps once per line (quadratic in the number of
# lines). A line is added on its own while the sink's text is empty (the sink
# then takes the current line as the line of its text); consecutive lines are
# one contiguous range of the source.
mp_copy_datalines <- function(src, i, ses, sink) {
  n <- src$n
  cp <- src$cp
  four <- sink$dl4
  mapped <- !is.null(src$line_of)
  p_from <- NA_integer_
  p_to <- NA_integer_
  flush <- function() {
    if (!is.na(p_from)) {
      sink$add(src_text(src, p_from, p_to), mapped = mapped)
      p_from <<- NA_integer_
    }
    invisible()
  }
  e <- i
  while (e <= n && cp[e] != 10L) {
    e <- e + 1L
  }
  # (the last line of the text may have no line break: up to its end)
  sink$add(src_text(src, i, min(e, n)), mapped = mapped)
  i <- e + 1L
  chunk <- 4096L
  while (i <= n) {
    hi <- min(n, i + chunk - 1L)
    chunk <- 2L * chunk
    nl <- i - 1L + which(cp[i:hi] == 10L)
    if (hi < n && !length(nl)) {
      next
    }
    # the lines that end in this window (the last one of the text may have no
    # line break): from `starts` to the break at `ends` (n + 1 for none)
    ends <- if (hi == n && (!length(nl) || nl[length(nl)] < n)) c(nl, n + 1L) else nl
    starts <- c(i, ends[-length(ends)] + 1L)
    if (four) {
      at <- starts + 3L
      ok <- at < ends
      ok[ok] <- cp[starts[ok]] == 59L &
        cp[starts[ok] + 1L] == 59L &
        cp[starts[ok] + 2L] == 59L &
        cp[at[ok]] == 59L
      term <- which(ok)[1L]
    } else {
      # the first non-blank of each line (none before its end: a blank line)
      w <- seq.int(starts[1L], length.out = max(ends[length(ends)] - starts[1L], 0L))
      nb <- w[!is_ws_cp(cp[w])]
      first <- nb[findInterval(starts - 1L, nb) + 1L]
      ok <- !is.na(first) & first < ends
      ok[ok] <- cp[first[ok]] == 59L
      term <- which(ok)[1L]
    }
    n_data <- if (is.na(term)) length(starts) else term - 1L
    k <- 1L
    while (k <= n_data && sink$acc_n == 0L && is.na(p_from)) {
      if (mapped) {
        ses$line <- src$line_of[starts[k]]
      }
      sink$add(src_text(src, starts[k], min(ends[k], n)), mapped = mapped)
      k <- k + 1L
    }
    if (k <= n_data) {
      if (is.na(p_from)) {
        p_from <- starts[k]
      }
      p_to <- min(ends[n_data], n)
      if (mapped) {
        ses$line <- src$line_of[starts[n_data]]
      }
    }
    if (!is.na(term)) {
      s <- starts[term]
      stop_at <- if (four) s + 3L else first[term]
      flush()
      sink$add(src_text(src, s, stop_at), mapped = mapped)
      sink$end_datalines()
      return(stop_at + 1L)
    }
    i <- ends[length(ends)] + 1L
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

# The text T of a macro definition body for the NOTE places of its generated
# code: after %macro ...; up
# to %mend, with /* */ comments removed, %let ...; statements and the white
# space after them removed, and the leading white space run replaced by one
# blank; everything else as written (a line break one character, later lines'
# indentation kept).  `map[i]`: the 1-based position in T of body character
# i, NA when it was removed.
mp_place_text <- function(body) {
  cp <- utf8ToInt(body)
  n <- length(cp)
  ws_cp <- c(32L, 9L, 10L, 13L)
  keep <- rep(TRUE, n)
  # 1. /* ... */ comments
  i <- 1L
  while (i <= n) {
    if (cp[i] == 47L && i < n && cp[i + 1L] == 42L) {
      j <- i + 2L
      while (j < n && !(cp[j] == 42L && cp[j + 1L] == 47L)) {
        j <- j + 1L
      }
      end <- min(n, j + 1L)
      keep[i:end] <- FALSE
      i <- end + 1L
    } else {
      i <- i + 1L
    }
  }
  # 2. %let ...; and the white space after it
  i <- 1L
  while (i <= n) {
    if (
      keep[i] &&
        cp[i] == 37L &&
        i + 3L <= n &&
        tolower(intToUtf8(cp[(i + 1L):(i + 3L)])) == "let" &&
        (i + 4L > n || !is_name_cp(cp[i + 4L]))
    ) {
      j <- i + 4L
      q <- 0L
      while (j <= n && !(keep[j] && cp[j] == 59L && q == 0L)) {
        if (keep[j]) {
          if (cp[j] == 34L || cp[j] == 39L) {
            q <- if (q == 0L) {
              cp[j]
            } else if (q == cp[j]) {
              0L
            } else {
              q
            }
          }
        }
        j <- j + 1L
      }
      if (j <= n) {
        keep[i:j] <- FALSE
        j <- j + 1L
        while (j <= n && cp[j] %in% ws_cp) {
          if (keep[j]) {
            keep[j] <- FALSE
          }
          j <- j + 1L
        }
        i <- j
        next
      }
    }
    i <- i + 1L
  }
  # 3. the leading white space run -> one blank
  first <- which(keep)[1L]
  lead <- integer()
  lead_pos <- NA_integer_
  map <- rep(NA_integer_, n)
  if (!is.na(first) && cp[first] %in% ws_cp) {
    lead <- 32L
    lead_pos <- first
    i <- first
    while (i <= n && cp[i] %in% ws_cp) {
      if (keep[i]) {
        keep[i] <- FALSE
      }
      i <- i + 1L
    }
  }
  rem <- which(keep)
  txt <- c(lead, cp[rem])
  if (length(rem)) {
    map[rem] <- seq_along(rem) + length(lead)
  }
  if (!is.na(lead_pos)) {
    map[lead_pos] <- 1L
  }
  list(T = intToUtf8(txt), map = map)
}

# The reported columns and the 255-column pieces of the macro-place text T
# column = base + offset - 1; a
# token (a run of non-blanks) must fit in 255 columns, when the next token
# does not fit the piece ends after the last token that fitted and the next
# piece starts at the character after it, column 1.
mp_place_table <- function(txt, base) {
  cp <- utf8ToInt(txt)
  n <- length(cp)
  col <- rep(NA_integer_, n)
  piece <- rep(NA_integer_, n)
  if (!n) {
    return(list(col = col, piece = piece, n_piece = 0L))
  }
  # the tokens (maximal runs of non-blanks): vectorised
  isb <- cp == 32L | cp == 9L | cp == 10L | cp == 13L
  starts <- which(!isb & c(TRUE, isb[-n]))
  ends <- which(!isb & c(isb[-1], TRUE))
  nt <- length(starts)
  tok_len <- ends - starts + 1L
  # per piece: the tokens that fit are placed in one vectorised step; a wrap
  # takes another pass (a piece holds up to 255 columns, so usually one pass)
  j <- 1L
  pidx <- 0L
  n_piece <- 1L
  piece_start <- 1L
  while (j <= nt) {
    b <- if (pidx == 0L) base else 1L
    c0 <- b + (starts[j:nt] - piece_start)
    over <- which(c0 + tok_len[j:nt] - 1L > 255L)
    k_end <- if (!length(over)) {
      nt
    } else if (over[[1L]] == 1L) {
      # a token longer than a piece: placed as it is (no place is known for
      # such a token)
      j
    } else {
      j + over[[1L]] - 2L
    }
    len <- tok_len[j:k_end]
    idx <- sequence(len, from = starts[j:k_end])
    col[idx] <- rep(c0[seq_len(k_end - j + 1L)], len) + sequence(len) - 1L
    piece[idx] <- pidx
    if (k_end == nt) {
      break
    }
    piece_start <- ends[[k_end]] + 1L
    j <- k_end + 1L
    pidx <- pidx + 1L
    n_piece <- n_piece + 1L
  }
  list(col = col, piece = piece, n_piece = n_piece)
}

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
    return(mp_amp(src, ses, sink, mode, put_eq, in_dq))
  }
  i0 <- src$i
  k <- src$i + 1L
  name <- src_word(src, k)
  src$i <- k + nchar(name)
  # the macro-place context of a call: the
  # outermost call's program line and the base column of the call's text: its
  # column when only blanks precede it on its line (of the program, or of the
  # enclosing macro's text T), else 1
  ses$call_place <- NULL
  ws_cp <- c(32L, 9L, 13L, 160L)
  if (length(ses$frames) == 0L) {
    mline <- if (!is.null(src$line_of)) src$line_of[i0] else ses$line
    mbase <- 1L
    if (!is.null(src$col_of)) {
      cp <- src$cp
      ls <- i0
      while (ls > 1L && cp[ls - 1L] != 10L) {
        ls <- ls - 1L
      }
      pre <- if (i0 > ls) cp[ls:(i0 - 1L)] else integer()
      if (all(pre %in% ws_cp)) {
        mbase <- src$col_of[i0]
      }
    }
    ses$call_place <- list(
      line = mline,
      base = mbase,
      col = if (!is.null(src$col_of)) src$col_of[i0] else 1L
    )
  } else {
    fr <- ses$frames[[length(ses$frames)]]
    if (!is.null(src$mframe) && identical(src$mframe, fr)) {
      toff <- fr$mTmap[i0]
      if (!is.na(toff)) {
        cp <- fr$mTcp
        ls <- toff
        while (ls > 1L && cp[ls - 1L] != 10L) {
          ls <- ls - 1L
        }
        pre <- if (toff > ls) cp[ls:(toff - 1L)] else integer()
        base <- if (all(pre %in% ws_cp)) toff - ls + 1L else 1L
        ses$call_place <- list(line = fr$mline, base = base, col = fr$inv_col %||% 1L)
      }
    }
  }
  # an open-code %IF-%THEN-%DO leaves the program columns of the text on
  # its lines (the macro calls and statements in its blocks mark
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
mp_amp <- function(src, ses, sink, mode, put_eq, in_dq = FALSE) {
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
    if (mv_rt_probe(ses, sink, run, mode, in_dq)) {
      return(invisible())
    }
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
