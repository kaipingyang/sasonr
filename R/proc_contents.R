# PROC CONTENTS and PROC DATASETS (basic): data set descriptors, the
# variable attribute listing, OUT= and the DATASETS member/attribute
# management statements (DELETE, CHANGE, MODIFY, APPEND, CONTENTS, KILL).

# Shared ---------------------------------------------------------------------------

contents_fmt_text <- function(f) {
  if (is.null(f)) {
    return("")
  }
  toupper(f$text)
}

# Parse a CONTENTS statement / PROC CONTENTS options (until `;`).
parse_contents_opts <- function(p, line, what) {
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax(paste("missing semicolon after", what), line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in", what), line)
    }
    o <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      if (o %in% c("data", "out")) {
        if (o == "data" && is_kw(p, "_all_")) {
          abort_unsupported("CONTENTS DATA=_ALL_", oline)
        }
        opts[[o]] <- parse_ds_ref(p, if (o == "data") "input" else "output")
        if (o == "data" && opts$data$name == "_all_") {
          abort_unsupported("CONTENTS DATA=_ALL_", oline)
        }
        if (o == "data" && !is.null(opts$data$libref)) {
          abort_unsupported(
            paste0(
              what,
              " of a member of a permanent library (its sort information and host fields are not read)"
            ),
            oline
          )
        }
        next
      }
      v <- tolower(parse_opt_value(p, o, oline))
      if (o == "order") {
        if (!v %in% c("varnum", "ignorecase", "collate", "casecollate")) {
          abort_syntax(paste0("Invalid ORDER= value ", toupper(v)), oline)
        }
        opts$order <- v
      } else if (o == "memtype") {
        if (v != "data") abort_unsupported(paste0("MEMTYPE=", toupper(v)), oline)
      } else {
        abort_unsupported(paste0(what, " option ", toupper(o), "="), oline)
      }
      next
    }
    if (
      !o %in%
        c("noprint", "varnum", "short", "position", "details", "nodetails", "nods", "centiles")
    ) {
      abort_unsupported(paste0(what, " option ", toupper(o)), oline)
    }
    if (o == "centiles") {
      abort_unsupported(paste0(what, " option CENTILES"), oline)
    }
    opts[[o]] <- TRUE
    advance(p)
  }
  advance(p)
  opts
}

parse_proc_contents <- function(p, line) {
  advance(p)
  start <- p$pos
  opts <- parse_contents_options(p, line, "contents")
  # the text of the options (the R call of the step, proc_api.R; the option
  # parser reads the semicolon too)
  opt_text <- if (p$pos - 1L > start) tok_render(p, start, p$pos - 2L)
  body <- proc_parse_body(p, "contents", parse_contents_stmt)
  list(
    type = "proc",
    name = "contents",
    line = line,
    options = opts,
    stmts = body$stmts,
    titles = body$titles,
    opt_text = opt_text
  )
}

# The options of the PROC CONTENTS statement, with its semicolon.
parse_contents_options <- function(p, line, pname) parse_contents_opts(p, line, "PROC CONTENTS")

# PROC CONTENTS has no statements.
parse_contents_stmt <- function(p, kw, sline) {
  abort_syntax(paste0("Statement ", toupper(kw), " is not valid in PROC CONTENTS"), sline)
}

# Rows of the variable table (attributes of one member).
contents_vars <- function(m) {
  vars <- m$vars
  disp <- vapply(vars, function(v) m$disp[[v]] %||% v, "")
  type <- vapply(vars, function(v) m$type[[v]], "")
  len <- vapply(vars, function(v) vctrs::vec_cast(m$len[[v]] %||% 8L, integer()), 1L)
  list(
    vars = vars,
    disp = unname(disp),
    type = unname(type),
    len = unname(len),
    fmt = unname(vapply(vars, function(v) contents_fmt_text(m$formats[[v]]), "")),
    infmt = unname(vapply(vars, function(v) contents_fmt_text(m$informats[[v]]), "")),
    label = unname(vapply(vars, function(v) m$labels[[v]] %||% "", ""))
  )
}

# Byte offsets in the observation buffer: numeric variables first, then
# character variables, each group in creation order.
contents_npos <- function(cv) {
  pos <- integer(length(cv$vars))
  at <- 0L
  for (k in c(which(cv$type == "num"), which(cv$type == "char"))) {
    pos[k] <- at
    at <- at + cv$len[k]
  }
  list(npos = pos, obslen = at)
}

contents_alpha_order <- function(disp, how = "ascii") {
  if (how %in% c("ignorecase", "casecollate")) {
    order(toupper(disp), disp, method = "radix")
  } else {
    order(disp, method = "radix")
  }
}

# The description of a member that PROC CONTENTS prints and writes (`m` its
# metadata): the variables in creation order (contents_vars()), the parts of
# their formats and informats, and the data set label, type and sort
# information.  The same from the metadata of a session's member and from the
# column attributes of a data frame (proc_form_import()), so the step and the
# procedure form build the same computation.
contents_member <- function(m) {
  cv <- contents_vars(m)
  fpart <- function(f, part) {
    vapply(
      cv$vars,
      function(v) {
        x <- f[[v]]
        if (is.null(x)) {
          return(0)
        }
        val <- if (part == "w") x$w else x$d
        if (is.null(val) || is.na(val)) 0 else as.numeric(val)
      },
      1,
      USE.NAMES = FALSE
    )
  }
  fname <- function(f) {
    vapply(
      cv$vars,
      function(v) {
        x <- f[[v]]
        if (is.null(x)) "" else toupper(paste0(if (isTRUE(x$char)) "$", x$name))
      },
      "",
      USE.NAMES = FALSE
    )
  }
  c(
    cv,
    list(
      fmtname = fname(m$formats),
      fmtw = fpart(m$formats, "w"),
      fmtd = fpart(m$formats, "d"),
      infname = fname(m$informats),
      infw = fpart(m$informats, "w"),
      infd = fpart(m$informats, "d"),
      memlabel = m$memlabel %||% "",
      typemem = m$typemem %||% "",
      sortedby = m[["sortedby", exact = TRUE]],
      sortedby_unknown = isTRUE(m$sortedby_unknown)
    )
  )
}

contents_var_table <- function(cv, idx, title, ls) {
  num <- as.character(idx)
  cols <- list(
    list(parts = "#", width = max(1L, nchar(num)), right = FALSE, cells = num),
    list(
      parts = "Variable",
      width = max(8L, nchar(cv$disp[idx])),
      right = FALSE,
      cells = cv$disp[idx]
    ),
    list(
      parts = "Type",
      width = 4L,
      right = FALSE,
      cells = ifelse(cv$type[idx] == "char", "Char", "Num")
    ),
    list(
      parts = "Len",
      width = max(3L, nchar(as.character(cv$len[idx]))),
      right = TRUE,
      cells = as.character(cv$len[idx])
    )
  )
  if (any(nzchar(cv$fmt))) {
    cols <- c(
      cols,
      list(list(
        parts = "Format",
        width = max(6L, nchar(cv$fmt[idx])),
        right = FALSE,
        cells = cv$fmt[idx]
      ))
    )
  }
  if (any(nzchar(cv$infmt))) {
    cols <- c(
      cols,
      list(list(
        parts = "Informat",
        width = max(8L, nchar(cv$infmt[idx])),
        right = FALSE,
        cells = cv$infmt[idx]
      ))
    )
  }
  if (any(nzchar(cv$label))) {
    # trailing blanks of a label do not widen the column
    labs <- chr_rtrim(cv$label[idx])
    cols <- c(
      cols,
      list(list(
        parts = "Label",
        width = max(5L, nchar(labs)),
        right = FALSE,
        cells = labs
      ))
    )
  }
  # a table wider than the line: the gaps narrow and the labels wrap, by a
  # rule not supported (fail loud)
  if (table_width(cols, 4L) > ls) {
    abort_unsupported("a PROC CONTENTS variable table wider than LINESIZE (long labels or formats)")
  }
  tb <- render_table(cols, gap = 4L, rule = FALSE)
  # an empty line under the column headings; two empty lines end the table
  tb <- c(tb[1L], "", tb[-1L], "", "")
  # the heading is centred over the table (rounding up), the table under a
  # wider heading starts in the first column; under CENTER a wider heading is
  # centred on its own (rounding up)
  w <- table_width(cols, 4L)
  if (nchar(title) > w) {
    return(lst_c(lst_lines_up(c(title, "")), lst_unit(tb)))
  }
  lst_unit(c(paste0(strrep(" ", ceiling((w - nchar(title)) / 2)), title), "", tb))
}


# The listing and the OUT= data set of PROC CONTENTS (or of the CONTENTS
# statement of PROC DATASETS, `proc`): member `name` of WORK with `nobs`
# observations, described by `cm` (contents_member()), with the options `sp`
# (NOPRINT, VARNUM, SHORT, POSITION, ORDER=), the OUT= reference `out` and
# the line size `ls`.  Returns list(listing, out).  Created and Last Modified
# (CRDATE, MODATE) are the time the step runs.
contents_output <- function(name, nobs, cm, sp, out = NULL, ls = 132L, proc = "CONTENTS") {
  cv <- cm
  np <- contents_npos(cv)
  n <- length(cv$vars)
  if (isTRUE(cm$sortedby_unknown)) {
    abort_unsupported(
      "PROC CONTENTS of a table whose sort information after PROC SQL is not supported (GROUP BY of several columns, DISTINCT of several columns, a set operation, a sorted data set read as it is)"
    )
  }
  lst <- character()
  if (!isTRUE(sp$noprint)) {
    now <- format(Sys.time(), "%m/%d/%Y %H:%M:%S")
    sorted <- if (!is.null(cm$sortedby)) "YES" else "NO"
    # numeric variables come first; the record is padded to a multiple of 8
    # when it holds an 8-byte numeric (shorter numerics and characters are not aligned)
    obslen <- if (any(cv$type == "num" & cv$len == 8L)) {
      vctrs::vec_cast(ceiling(np$obslen / 8) * 8, integer())
    } else {
      np$obslen
    }
    two <- function(a, av, b, bv) sprintf("%-21s%-57s%-22s%s", a, av, b, bv)
    # centring units (listing_center.R): the procedure title, the attribute
    # table, each variable table and the sort information with their headings,
    # each line of the SHORT list
    lst <- lst_lines(c(paste0("The ", proc, " Procedure"), ""))
    # SHORT writes no data set attributes.  Two empty lines end the attribute
    # table.  The Engine/Host Dependent Information table that follows it in
    # the documented output (page size, pages, file name, owner, file size of
    # the member on disk) is not written: those values describe a file sasonr
    # does not create.
    if (!isTRUE(sp$short)) {
      lst <- lst_c(
        lst,
        lst_unit(c(
          two("Data Set Name", paste0("WORK.", toupper(name)), "Observations", nobs),
          two("Member Type", "DATA", "Variables", n),
          two("Engine", "V9", "Indexes", 0),
          two("Created", now, "Observation Length", obslen),
          two("Last Modified", now, "Deleted Observations", 0),
          two("Protection", "", "Compressed", "NO"),
          two("Data Set Type", cm$typemem, "Sorted", sorted),
          two("Label", cm$memlabel, "", ""),
          "Data Representation  SOLARIS_X86_64, LINUX_X86_64, ALPHA_TRU64, LINUX_IA64",
          "Encoding             utf-8  Unicode (UTF-8)",
          "",
          ""
        ))
      )
    }
    if (isTRUE(sp$short)) {
      idx <- if (isTRUE(sp$varnum) || identical(sp$order, "varnum")) {
        seq_len(n)
      } else {
        contents_alpha_order(cv$disp, sp$order %||% "ascii")
      }
      lst <- lst_c(
        lst,
        lst_lines(c(
          if (isTRUE(sp$varnum) || identical(sp$order, "varnum")) {
            paste0("Variables in Creation Order")
          } else {
            paste0("Alphabetic List of Variables for WORK.", toupper(name))
          },
          "",
          paste(cv$disp[idx], collapse = " "),
          ""
        ))
      )
    } else {
      if (isTRUE(sp$varnum) || identical(sp$order, "varnum")) {
        lst <- lst_c(lst, contents_var_table(cv, seq_len(n), "Variables in Creation Order", ls))
      } else {
        lst <- lst_c(
          lst,
          contents_var_table(
            cv,
            contents_alpha_order(cv$disp, sp$order %||% "ascii"),
            "Alphabetic List of Variables and Attributes",
            ls
          )
        )
        if (isTRUE(sp$position)) {
          lst <- lst_c(lst, contents_var_table(cv, seq_len(n), "Variables in Creation Order", ls))
        }
      }
    }
    if (!is.null(cm$sortedby)) {
      if (isTRUE(cm$sortedby$noduprec)) {
        abort_unsupported(
          "PROC CONTENTS of a data set sorted with NODUPREC (its sort option line is not implemented)"
        )
      }
      st <- c(
        paste0(
          "Sortedby       ",
          paste(
            ifelse(cm$sortedby$descending, paste("DESCENDING", cm$sortedby$vars), cm$sortedby$vars),
            collapse = " "
          )
        ),
        "Validated      YES",
        "Character Set  ASCII",
        if (isTRUE(cm$sortedby$nodupkey)) "Sort Option    NODUPKEY"
      )
      # the heading centred over the table, rounding down
      lst <- lst_c(
        lst,
        lst_unit(c(
          paste0(strrep(" ", max(0L, (max(nchar(st)) - 16L) %/% 2L)), "Sort Information"),
          "",
          st,
          ""
        ))
      )
    }
  }
  res_out <- list()
  if (!is.null(out)) {
    ord <- order(cv$disp, method = "radix")
    crdate <- as.numeric(difftime(Sys.time(), as.POSIXct("1960-01-01", tz = "UTC"), units = "secs"))
    sb <- cm$sortedby
    data <- list(
      libname = rep("WORK", n),
      memname = rep(toupper(name), n),
      memlabel = rep(cm$memlabel, n),
      typemem = rep(cm$typemem, n),
      name = cv$disp[ord],
      type = ifelse(cv$type[ord] == "num", 1, 2),
      length = as.numeric(cv$len[ord]),
      varnum = as.numeric(seq_len(n)[ord]),
      label = cv$label[ord],
      format = cm$fmtname[ord],
      formatl = cm$fmtw[ord],
      formatd = cm$fmtd[ord],
      informat = cm$infname[ord],
      informl = cm$infw[ord],
      informd = cm$infd[ord],
      just = ifelse(cv$type[ord] == "num", 1, 0),
      npos = as.numeric(np$npos[ord]),
      nobs = rep(nobs, n),
      engine = rep("V9", n),
      crdate = rep(crdate, n),
      modate = rep(crdate, n),
      delobs = rep(0, n),
      idxusage = rep("NONE", n),
      memtype = rep("DATA", n),
      idxcount = rep(0, n),
      protect = rep("---", n),
      flags = rep("---", n),
      compress = rep("NO", n),
      reuse = rep("NO", n),
      sorted = rep(if (is.null(sb)) NA_real_ else 1, n),
      sortedby = vapply(
        cv$vars[ord],
        function(v) if (is.null(sb) || !v %in% sb$vars) NA_real_ else as.numeric(match(v, sb$vars)),
        1,
        USE.NAMES = FALSE
      ),
      charset = rep("", n),
      collate = rep("", n),
      nodupkey = rep(if (isTRUE(sb$nodupkey)) "YES" else "NO", n),
      noduprec = rep(if (isTRUE(sb$noduprec)) "YES" else "NO", n),
      encrypt = rep("NO", n),
      pointobs = rep("YES", n),
      genmax = rep(0, n),
      gennum = rep(NA_real_, n),
      gennext = rep(NA_real_, n),
      transcod = rep("YES", n)
    )
    spec <- list(
      c("libname", "LIBNAME", 8, "Library Name"),
      c("memname", "MEMNAME", 32, "Library Member Name"),
      c("memlabel", "MEMLABEL", 256, "Data Set Label"),
      c("typemem", "TYPEMEM", 8, "Special Data Set Type (From TYPE=)"),
      c("name", "NAME", 32, "Variable Name"),
      c("type", "TYPE", NA, "Variable Type"),
      c("length", "LENGTH", NA, "Variable Length"),
      c("varnum", "VARNUM", NA, "Variable Number"),
      c("label", "LABEL", 256, "Variable Label"),
      c("format", "FORMAT", 32, "Variable Format"),
      c("formatl", "FORMATL", NA, "Format Length"),
      c("formatd", "FORMATD", NA, "Number of Format Decimals"),
      c("informat", "INFORMAT", 32, "Variable Informat"),
      c("informl", "INFORML", NA, "Informat Length"),
      c("informd", "INFORMD", NA, "Number of Informat Decimals"),
      c("just", "JUST", NA, "Justification"),
      c("npos", "NPOS", NA, "Position in Buffer"),
      c("nobs", "NOBS", NA, "Observations in Data Set"),
      c("engine", "ENGINE", 8, "Engine Name"),
      c("crdate", "CRDATE", NA, "Create Date"),
      c("modate", "MODATE", NA, "Last Modified Date"),
      c("delobs", "DELOBS", NA, "Deleted Observations in Data Set"),
      c("idxusage", "IDXUSAGE", 9, "Use of Variable in Indexes"),
      c("memtype", "MEMTYPE", 8, "Library Member Type"),
      c("idxcount", "IDXCOUNT", NA, "Number of Indexes for Data Set"),
      c("protect", "PROTECT", 3, "Password Protection (Read Write Alter)"),
      c("flags", "FLAGS", 3, "Update Flags (Protect Contribute Add)"),
      c("compress", "COMPRESS", 8, "Compression Routine"),
      c("reuse", "REUSE", 3, "Reuse Space"),
      c("sorted", "SORTED", NA, "Sorted and/or Validated"),
      c("sortedby", "SORTEDBY", NA, "Position of Variable in Sortedby Clause"),
      c("charset", "CHARSET", 8, "Host Character Set"),
      c("collate", "COLLATE", 8, "Collating Sequence"),
      c("nodupkey", "NODUPKEY", 3, "Sort Option: No Duplicate Keys"),
      c("noduprec", "NODUPREC", 3, "Sort Option: No Duplicate Records"),
      c("encrypt", "ENCRYPT", 8, "Encryption Routine"),
      c("pointobs", "POINTOBS", 3, "Point to Observations"),
      c("genmax", "GENMAX", NA, "Maximum Number of Generations"),
      c("gennum", "GENNUM", NA, "Generation Number"),
      c("gennext", "GENNEXT", NA, "Next Generation Number"),
      c("transcod", "TRANSCOD", 3, "Character Variables Transcoded")
    )
    cols <- lapply(spec, function(s) {
      char <- !is.na(s[3])
      list(
        name = s[1],
        disp = s[2],
        char = char,
        len = if (char) as.integer(s[3]) else 8L,
        label = s[4],
        fmt = if (s[1] %in% c("crdate", "modate")) {
          list(name = "datetime", w = 16L, d = NA_integer_, char = FALSE, text = "DATETIME16.")
        } else {
          NULL
        }
      )
    })
    names(data) <- vapply(spec, `[`, "", 1)
    res_out[[out$name]] <- proc_out_options(
      tibble::as_tibble(data),
      proc_out_meta(cols),
      out$options
    )
  }
  list(listing = lst, out = res_out)
}

# The procedure form (spec 12) ------------------------------------------------

# The computation of a PROC CONTENTS step (registry `form$step_spec`): the
# member it describes (DATA=, else _LAST_), its description
# (contents_member()), the options and the OUT= reference.  `inp` reads the
# member (the step layer drops the read NOTE: `reads_reset`).
contents_step_spec <- function(step, meta, last) {
  meta <- lapply(meta, meta_list)
  o <- step$options
  ref <- o$data
  if (is.null(ref)) {
    if (is.null(last)) {
      abort_runtime("There is no default input data set (_LAST_ is _NULL_)", step$line)
    }
    ref <- list(name = last, options = list())
  }
  if (length(ref$options) > 0) {
    abort_unsupported("data set options on PROC CONTENTS DATA=", step$line)
  }
  m <- meta[[ref$name]]
  if (is.null(m)) {
    abort_runtime(ds_missing_text(ref$name), step$line)
  }
  opts <- Filter(Negate(is.null), o[c("noprint", "varnum", "short", "position", "order")])
  list(
    spec = list(
      name = ref$name,
      member = contents_member(m),
      opts = if (length(opts)) opts else list(),
      out = o$out,
      line = step$line
    ),
    inp = proc_input(step, meta, last),
    warnings = character()
  )
}

# The OUT= data set of a PROC CONTENTS computation `spec` as the translation
# knows it (registry `form$outputs`): its name; its metadata comes with the
# result.
contents_form_outputs <- function(spec) {
  list(names = spec$out$name %||% character(), meta = list(), warnings = character())
}

# The computation of PROC CONTENTS (registry `compute`): no ODS tables, the
# listing and the OUT= data set; the step reads no observations, so the
# step layer writes no read NOTE (`reads_reset`).
contents_compute <- function(df, spec, settings) {
  r <- contents_output(spec$name, nrow(df), spec$member, spec$opts, spec$out, settings$linesize)
  list(
    tables = list(),
    data = r$out,
    listing = r$listing,
    events = character(),
    reads_reset = TRUE
  )
}

#' Options of the PROC CONTENTS statement
#'
#' Builds the `options` argument of [sas_proc_contents()]: one argument per
#' option of the PROC CONTENTS statement that sasonr implements, with the
#' default of the statement. An option that is not an argument here is not
#' implemented. A plain list (`options = list(varnum = TRUE)`) is accepted
#' too and checked by the same rules. The input data set (`data`) and the
#' output data set (`out`) are arguments of the procedure, not options.
#'
#' @param noprint No printed output (the OUT= data set only).
#' @param varnum The variables in creation order instead of alphabetic order.
#' @param short Only the list of variable names.
#' @param position The variables in creation order as well, after the
#'   alphabetic list.
#' @param details,nodetails,nods Accepted; they do not change the output
#'   for one data set.
#' @param order The order of the variables: alphabetic by default (as
#'   `"collate"`), `"casecollate"` or `"ignorecase"` (alphabetic ignoring
#'   case), or `"varnum"` (creation order).
#' @param memtype The member type: only `"data"`.
#' @return A `sasonr_proc_options` object: the options given, in the order
#'   given (switches that are `FALSE` and values that are `NULL` left out).
#' @examples
#' sas_contents_options(varnum = TRUE)
#' adsl <- data.frame(usubjid = c("S01", "S02"), age = c(34, 41))
#' adsl |> sas_proc_contents(options = sas_contents_options(short = TRUE))
#' @export
sas_contents_options <- function(
  noprint = FALSE,
  varnum = FALSE,
  short = FALSE,
  position = FALSE,
  details = FALSE,
  nodetails = FALSE,
  nods = FALSE,
  order = NULL,
  memtype = NULL
) {
  nms <- proc_options_names(sys.call(), names(formals(sys.function())))
  proc_options_new("contents", mget(nms, envir = environment()))
}

#' PROC CONTENTS
#'
#' The procedure form of PROC CONTENTS: the description of a data frame as a
#' SAS data set, without a session. The result is a value (a
#' `sasonr_proc_result`) that holds the listing (the data set attributes and
#' the variables with their type, length, format, informat and label) and the
#' OUT= data set; nothing is printed until the result is printed.
#'
#' In a session the same call runs as a step inside [sas_proc_step()]: there
#' `data` names a data set of the session (`data = "adsl"`), and the step
#' writes the log, the listing and the OUT= data set of the session. Inside
#' `sas_proc_step()` the call is not run as written: the step gives it the
#' data set of the session, with the metadata of the session, and the
#' settings of the session.
#'
#' The options of the PROC statement are one argument, `options`
#' ([sas_contents_options()] or a plain list); `data` and `out` are arguments
#' of their own. PROC CONTENTS has no statements.
#'
#' A data frame is described as the data set `WORK.<name>`, `<name>` the name
#' of the variable it is given as (`DATA` when that is not a sasonr name):
#'
#' * each column is a variable, in the order of the columns (the creation
#'   order); character columns have type `Char`, the others `Num` (Date,
#'   POSIXct and hms columns are converted, as for [sas_proc_means()]);
#' * the length is the `sasonr.length` attribute of a column, else the
#'   longest value in bytes for a character column and 8 for a number;
#' * the format and informat are the format attributes of haven, the label
#'   the `label` attribute;
#' * the data set label is the `label` attribute of the data frame, the data
#'   set type its `sasonr.typemem` attribute;
#' * Created and Last Modified are the time the procedure runs, when the
#'   data frame becomes a WORK data set; the engine, the encoding and the
#'   other data set attributes are those of a WORK data set.
#'
#' A data frame that carries sort information (the `sasonr.sortedby`
#' attribute) fails loud, as in [sas_work_add()]: the sort information of
#' a data frame is not checked yet. In a session the sort information of a
#' sorted data set is shown.
#'
#' @param data A data frame (the data set described).
#' @param ... Not used: PROC CONTENTS has no statements.
#' @param out The name of the OUT= data set (a string): one row per variable.
#' @param options The options of the PROC statement:
#'   [sas_contents_options()], or a list of them.
#' @param .settings The settings the procedure reads (LINESIZE, the TITLE
#'   lines that head the listing, ...): [sas_settings()].
#' @return A `sasonr_proc_result`, with the printing of the result of
#'   [sas_proc_means()]. Its ODS tables are not available (`res@ods`
#'   stops with an error): `res@out` gives the OUT= data
#'   set, [sas_ods_listing()] the listing, [sas_log()] the messages; `res$call`
#'   the call.
#' @examples
#' adsl <- data.frame(usubjid = c("S01", "S02"), age = c(34, 41))
#' attr(adsl$age, "label") <- "Age (years)"
#' res <- adsl |> sas_proc_contents(options = sas_contents_options(varnum = TRUE))
#' sas_ods_listing(res)
#' # the OUT= data set, without printed output
#' res <- adsl |>
#'   sas_proc_contents(
#'     out = "meta",
#'     options = sas_contents_options(noprint = TRUE)
#'   )
#' res@out$meta[, c("NAME", "TYPE", "LENGTH", "LABEL")]
#' @export
sas_proc_contents <- function(data, ..., out = NULL, options = NULL, .settings = sas_settings()) {
  proc_form_call(
    "contents",
    list(data = data, out = out),
    list(data = substitute(data)),
    rlang::enexprs(...),
    options,
    NULL,
    .settings,
    match.call()
  )
}

# PROC DATASETS ---------------------------------------------------------------------

parse_proc_datasets <- function(p, line) {
  advance(p)
  start <- p$pos
  opts <- parse_datasets_options(p, line, "datasets")
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  advance(p)
  parse_datasets_group(p, line, list(options = opts, opt_text = opt_text))
}

# The statements of PROC DATASETS up to its QUIT, the next step or the end of
# the text, as a step with the options of the PROC statement (`dd`:
# list(options, opt_text)).  Also a RUN group of the procedure after an earlier
# RUN: the procedure is still active, and the group runs with the options of
# its PROC statement (code_sink(), engine_datasets_open()).
parse_datasets_group <- function(p, line, dd) {
  body <- proc_parse_body(p, "datasets", parse_datasets_stmt, run_ends = FALSE)
  # a RUN before QUIT (or the end of the step) ends nothing the end of the
  # step does not end; one between statements ends a RUN group (and MODIFY)
  stmts <- body$stmts
  while (length(stmts) && identical(stmts[[length(stmts)]]$stmt, "run")) {
    stmts <- stmts[-length(stmts)]
  }
  list(
    type = "proc",
    name = "datasets",
    line = line,
    options = dd$options,
    stmts = stmts,
    titles = body$titles,
    opt_text = dd$opt_text
  )
}

# The options of the PROC DATASETS statement (up to the semicolon, which it
# leaves).  LIBRARY= takes WORK only, MEMTYPE= DATA only; neither is kept.
parse_datasets_options <- function(p, line, pname) {
  opts <- list()
  while (tk_type(p) != "semi") {
    if (at_eof(p)) {
      abort_syntax("missing semicolon after PROC DATASETS", line)
    }
    if (tk_type(p) != "name") {
      abort_syntax(paste("unexpected", tok_desc(p), "in PROC DATASETS"), line)
    }
    o <- tk_low(p)
    oline <- tk_line(p)
    if (is_op(p, "=", 1L)) {
      advance(p, 2L)
      v <- tolower(parse_opt_value(p, o, oline))
      if (o %in% c("library", "lib", "ddname", "dd")) {
        if (v != "work") {
          abort_unsupported(paste0("library ", toupper(v), " (only WORK is available)"), oline)
        }
      } else if (o %in% c("memtype", "mt", "mtype")) {
        if (v != "data") abort_unsupported(paste0("MEMTYPE=", toupper(v)), oline)
      } else {
        abort_unsupported(paste0("PROC DATASETS option ", toupper(o), "="), oline)
      }
      next
    }
    if (!o %in% c("nolist", "nodetails", "details", "kill", "noprint", "nowarn", "force")) {
      abort_unsupported(paste0("PROC DATASETS option ", toupper(o)), oline)
    }
    opts[[o]] <- TRUE
    advance(p)
  }
  if (!isTRUE(opts$nolist) && !isTRUE(opts$noprint)) {
    abort_unsupported("PROC DATASETS directory listing (use NOLIST)", line)
  }
  opts
}

# A statement of PROC DATASETS (`kw` its keyword, at the current token).
parse_datasets_stmt <- function(p, kw, sline) {
  switch(
    kw,
    delete = {
      s <- parse_items_stmt(p, "delete")
      s
    },
    save = abort_unsupported("DATASETS SAVE", sline),
    change = {
      advance(p)
      pairs <- character()
      while (tk_type(p) == "name" && is_op(p, "=", 1L)) {
        pairs[tk_low(p)] <- tk_low(p, 2L)
        advance(p, 3L)
      }
      if (is_op(p, "/")) {
        abort_unsupported("CHANGE statement options", sline)
      }
      expect_semi(p, "CHANGE")
      list(stmt = "change", pairs = pairs, line = sline)
    },
    modify = {
      advance(p)
      ref <- parse_ds_ref_dslabel(p, sline)
      if (is_op(p, "/")) {
        abort_unsupported("MODIFY statement options", sline)
      }
      expect_semi(p, "MODIFY")
      list(stmt = "modify", name = ref$name, label = ref$label, line = sline)
    },
    format = parse_format_stmt(p),
    informat = {
      s <- parse_format_stmt(p)
      s$stmt <- "informat"
      s
    },
    label = parse_dd_label(p),
    rename = {
      advance(p)
      pairs <- parse_rename_pairs(p, paren = FALSE)
      expect_semi(p, "RENAME")
      list(stmt = "rename", pairs = pairs, line = sline)
    },
    attrib = parse_dd_attrib(p),
    length = {
      while (tk_type(p) != "semi") {
        advance(p)
      }
      advance(p)
      list(stmt = "length_ignored", line = sline)
    },
    contents = {
      advance(p)
      list(stmt = "contents", opts = parse_contents_opts(p, sline, "CONTENTS"), line = sline)
    },
    append = {
      advance(p)
      o <- list()
      while (tk_type(p) == "name") {
        k <- tk_low(p)
        if (k == "force") {
          o$force <- TRUE
          advance(p)
          next
        }
        if (!k %in% c("base", "data", "out", "new") || !is_op(p, "=", 1L)) {
          abort_unsupported(paste0("APPEND option ", toupper(k)), sline)
        }
        advance(p, 2L)
        r <- parse_ds_ref(p, if (k == "data") "input" else "output")
        o[[
          if (k %in% c("out")) {
            "base"
          } else if (k == "new") {
            "data"
          } else {
            k
          }
        ]] <- r
      }
      if (is_op(p, "/")) {
        advance(p)
        while (tk_type(p) == "name") {
          if (tk_low(p) != "force") {
            abort_unsupported(paste0("APPEND option ", toupper(tk_val(p))), sline)
          }
          o$force <- TRUE
          advance(p)
        }
      }
      expect_semi(p, "APPEND")
      list(stmt = "append", base = o$base, data = o$data, force = isTRUE(o$force), line = sline)
    },
    page = {
      advance(p)
      expect_semi(p, "PAGE")
      NULL
    },
    footnote = ,
    footnote1 = ,
    options = parse_global_stmt(p),
    abort_unsupported(paste0("PROC DATASETS statement ", toupper(kw)), sline)
  )
}

parse_ds_ref_dslabel <- function(p, line) {
  if (tk_type(p) != "name") {
    abort_syntax("expected a data set name", line)
  }
  name <- tk_low(p)
  advance(p)
  if (tk_type(p) == "dot" && tk_type(p, 1L) == "name") {
    if (name != "work") {
      abort_unsupported(paste0("library ", toupper(name), " (only WORK is available)"), line)
    }
    name <- tk_low(p, 1L)
    advance(p, 2L)
  }
  label <- NULL
  if (tk_type(p) == "lparen") {
    advance(p)
    while (tk_type(p) != "rparen") {
      k <- tk_low(p)
      if (k != "label" || !is_op(p, "=", 1L)) {
        abort_unsupported(paste0("MODIFY data set option ", toupper(tk_val(p))), line)
      }
      advance(p, 2L)
      if (!tk_type(p) %in% c("str", "str_macro")) {
        abort_syntax("expected a quoted label", line)
      }
      label <- tk_val(p)
      advance(p)
    }
    advance(p)
  }
  list(name = name, label = label)
}

parse_dd_label <- function(p) {
  line <- tk_line(p)
  advance(p)
  labels <- list()
  while (tk_type(p) == "name" && is_op(p, "=", 1L)) {
    nm <- tk_low(p)
    advance(p, 2L)
    if (tk_type(p) %in% c("str", "str_macro")) {
      labels[[nm]] <- tk_val(p)
      advance(p)
    } else {
      labels[nm] <- list(NULL)
      labels[[nm]] <- ""
    }
  }
  expect_semi(p, "LABEL")
  list(stmt = "label", labels = labels, line = line)
}

# ATTRIB inside MODIFY: FORMAT= / INFORMAT= / LABEL= (empty values remove).
parse_dd_attrib <- function(p) {
  line <- tk_line(p)
  advance(p)
  groups <- list()
  while (tk_type(p) != "semi") {
    vars <- list()
    while (tk_type(p) == "name" && !is_op(p, "=", 1L)) {
      vars <- c(vars, list(parse_varlist_item(p)))
    }
    if (length(vars) == 0) {
      abort_syntax(paste("expected a variable in ATTRIB but found", tok_desc(p)), line)
    }
    g <- list(vars = vars, set = list())
    while (tk_type(p) == "name" && is_op(p, "=", 1L)) {
      o <- tk_low(p)
      advance(p, 2L)
      empty <- tk_type(p) == "semi" ||
        (tk_type(p) == "name" && (is_op(p, "=", 1L) || !is_format_ahead(p)))
      if (o %in% c("format", "informat")) {
        g$set[[o]] <- if (empty) list(remove = TRUE) else parse_format(p)
      } else if (o == "label") {
        if (tk_type(p) %in% c("str", "str_macro")) {
          g$set$label <- tk_val(p)
          advance(p)
        } else {
          g$set$label <- ""
        }
      } else {
        abort_unsupported(paste0("ATTRIB option ", toupper(o), "= in PROC DATASETS"), line)
      }
    }
    groups <- c(groups, list(g))
  }
  advance(p)
  list(stmt = "attrib", groups = groups, line = line)
}

# PROC DATASETS stores a format written as `w.d` under the name F.
dd_named_fmt <- function(f) {
  if (is.null(f) || nzchar(f$name) || isTRUE(f$char)) {
    return(f)
  }
  f$name <- "f"
  f$text <- paste0("F", f$text)
  f
}

# PROC DATASETS runs on the engine directly (it manages WORK members and their
# descriptors).
engine_datasets <- function(eng, step) {
  # (the procedure still works on the old meta-list shape; the session's
  # descriptors are converted at this boundary and back on exit)
  eng$session$meta <- lapply(eng$session$meta, meta_list)
  on.exit(
    {
      eng$session$meta <- lapply(eng$session$meta, meta_descriptor)
    },
    add = TRUE
  )
  notes <- character()
  # a DELETE of a member that does not exist (a NOTE)
  missing <- FALSE
  note <- function(x) notes <<- c(notes, x)
  exists_ds <- function(nm) exists(nm, envir = eng$session$work, inherits = FALSE)
  drop_ds <- function(nm) {
    rm(list = nm, envir = eng$session$work)
    eng$session$meta[[nm]] <- NULL
  }
  if (isTRUE(step$options$kill)) {
    for (nm in work_members(eng$session)) {
      note(sprintf("NOTE: Deleting WORK.%s (memtype=DATA).", toupper(nm)))
      drop_ds(nm)
    }
    eng$session$formats <- new.env(parent = emptyenv())
  }
  cur <- NULL
  modified <- NULL
  end_modify <- function() {
    if (!is.null(modified)) {
      note(sprintf("NOTE: MODIFY was successful for WORK.%s.DATA.", toupper(modified)))
    }
    modified <<- NULL
  }
  resolve_vars <- function(items, m, line) {
    st <- new_state(list())
    st$order <- m$vars
    st$info <- lapply(stats::setNames(m$vars, m$vars), function(v) {
      list(type = m$type[[v]], kind = "data")
    })
    vs <- resolve_items(items, st, line, register = FALSE)
    miss <- setdiff(vs, m$vars)
    if (length(miss) > 0) {
      abort_runtime(paste0("Variable ", toupper(miss[1]), " not found."), line)
    }
    vs
  }
  lst <- character()
  for (s in step$stmts) {
    if (identical(s$type, "global")) {
      engine_global(eng, s)
      next
    }
    if (!s$stmt %in% c("format", "informat", "label", "rename", "attrib", "length_ignored")) {
      end_modify()
    }
    switch(
      s$stmt,
      run = NULL,
      delete = {
        members <- work_members(eng$session)
        for (it in s$items) {
          nms <- switch(
            it$kind,
            name = it$name,
            prefix = members[startsWith(members, it$prefix)],
            range = expand_numbered_range(it$from, it$to, s$line),
            # DELETE _ALL_: not supported
            special = abort_unsupported(
              paste0("DELETE ", toupper(it$name), " in PROC DATASETS (not supported)"),
              s$line
            ),
            abort_unsupported("DELETE list form", s$line)
          )
          for (nm in nms) {
            if (exists_ds(nm)) {
              note(sprintf("NOTE: Deleting WORK.%s (memtype=DATA).", toupper(nm)))
              drop_ds(nm)
            } else if (it$kind == "name") {
              missing <- TRUE
              note(sprintf(
                "NOTE: The file WORK.%s (memtype=DATA) was not found, but appears on a DELETE statement.",
                toupper(nm)
              ))
            }
          }
        }
      },
      change = {
        for (old in names(s$pairs)) {
          new <- s$pairs[[old]]
          if (!exists_ds(old)) {
            abort_runtime(
              sprintf(
                "The file WORK.%s (memtype=DATA) was not found, but appears on a CHANGE statement.",
                toupper(old)
              ),
              s$line
            )
          }
          if (exists_ds(new)) {
            abort_runtime(
              sprintf(
                "Cannot rename WORK.%s to WORK.%s because WORK.%s already exists.",
                toupper(old),
                toupper(new),
                toupper(new)
              ),
              s$line
            )
          }
          assign(new, get(old, envir = eng$session$work), envir = eng$session$work)
          eng$session$meta[[new]] <- eng$session$meta[[old]]
          drop_ds(old)
          note(sprintf(
            "NOTE: Changing the name WORK.%s to WORK.%s (memtype=DATA).",
            toupper(old),
            toupper(new)
          ))
        }
      },
      modify = {
        if (!exists_ds(s$name)) {
          abort_runtime(ds_missing_text(s$name), s$line)
        }
        cur <- s$name
        modified <- s$name
        if (!is.null(s$label)) {
          eng$session$meta[[cur]]$memlabel <- s$label
        }
        eng$session$meta[[cur]]$sortedby <- eng$session$meta[[cur]][["sortedby", exact = TRUE]]
        # (a changed table: sql_order_input_sorted())
        eng$session$meta[[cur]]$sort_trust <- NULL
      },
      length_ignored = note(
        "NOTE: The LENGTH attribute cannot be changed and is therefore being ignored."
      ),
      format = ,
      informat = {
        if (is.null(cur)) {
          abort_syntax(paste(toupper(s$stmt), "statement without a preceding MODIFY"), s$line)
        }
        slot <- if (s$stmt == "format") "formats" else "informats"
        m <- eng$session$meta[[cur]]
        for (sp in s$specs) {
          for (v in resolve_vars(sp$vars, m, s$line)) {
            m[[slot]][[v]] <- dd_named_fmt(sp$fmt)
          }
        }
        eng$session$meta[[cur]] <- m
      },
      label = {
        if (is.null(cur)) {
          abort_syntax("LABEL statement without a preceding MODIFY", s$line)
        }
        m <- eng$session$meta[[cur]]
        for (v in names(s$labels)) {
          if (!v %in% m$vars) {
            abort_runtime(paste0("Variable ", toupper(v), " not found."), s$line)
          }
          m$labels[[v]] <- if (nzchar(s$labels[[v]])) s$labels[[v]] else NULL
        }
        eng$session$meta[[cur]] <- m
      },
      attrib = {
        if (is.null(cur)) {
          abort_syntax("ATTRIB statement without a preceding MODIFY", s$line)
        }
        m <- eng$session$meta[[cur]]
        for (g in s$groups) {
          for (v in resolve_vars(g$vars, m, s$line)) {
            for (k in names(g$set)) {
              val <- g$set[[k]]
              if (k == "label") {
                m$labels[[v]] <- if (nzchar(val)) val else NULL
              } else {
                slot <- if (k == "format") "formats" else "informats"
                m[[slot]][[v]] <- if (isTRUE(val$remove)) NULL else dd_named_fmt(val)
              }
            }
          }
        }
        eng$session$meta[[cur]] <- m
      },
      rename = {
        if (is.null(cur)) {
          abort_syntax("RENAME statement without a preceding MODIFY", s$line)
        }
        m <- eng$session$meta[[cur]]
        d <- get(cur, envir = eng$session$work)
        for (old in names(s$pairs)) {
          new <- s$pairs[[old]]
          if (!old %in% m$vars) {
            abort_runtime(
              paste0("Variable ", toupper(old), " is not on file WORK.", toupper(cur), "."),
              s$line
            )
          }
          if (new %in% m$vars) {
            abort_runtime(
              paste0("Variable ", toupper(new), " already exists on file WORK.", toupper(cur), "."),
              s$line
            )
          }
          ren <- function(l) {
            if (length(l) && old %in% names(l)) {
              names(l)[names(l) == old] <- new
            }
            l
          }
          m$vars[m$vars == old] <- new
          for (sl in c("type", "len", "formats", "informats", "labels", "disp")) {
            m[[sl]] <- ren(m[[sl]])
          }
          m$disp[[new]] <- new
          names(d)[names(d) == old] <- new
          note(sprintf("NOTE: Renaming variable %s to %s.", old, new))
        }
        assign(cur, d, envir = eng$session$work)
        eng$session$meta[[cur]] <- m
      },
      contents = {
        o <- s$opts
        ref <- o$data %||%
          (if (!is.null(cur)) list(name = cur, options = list())) %||%
          list(name = eng$session$last, options = list())
        m <- eng$session$meta[[ref$name]]
        d <- eng$session$work[[ref$name]]
        if (is.null(m) || is.null(d)) {
          abort_runtime(ds_missing_text(ref$name), s$line)
        }
        sp <- Filter(
          Negate(is.null),
          o[c("noprint", "varnum", "short", "position", "order")]
        )
        # the procedure form's computation, with the settings of the session
        settings <- settings_of_session(eng$session)
        r <- contents_output(
          ref$name,
          nrow(d),
          contents_member(m),
          sp,
          o$out,
          settings$linesize,
          proc = "DATASETS"
        )
        if (length(r$listing) > 0) {
          # the TITLE lines head the listing of the step once
          lst <- if (length(lst) == 0) {
            proc_listing_titles("contents", settings$titles, r$listing)
          } else {
            lst_c(lst, r$listing)
          }
        }
        eng$session$meta[names(r$out)] <- sas_rt_store(eng$session$work, r$out)
        if (length(r$out)) {
          mac_auto_unknown(
            eng$session$macro,
            c("syslast", "sysdsn"),
            paste0("a PROC DATASETS CONTENTS statement with OUT= (SAS line ", s$line, ")")
          )
        }
        for (nm in names(r$out)) {
          notes <- c(notes, dataset_note(nm, get(nm, envir = eng$session$work)))
        }
      },
      append = {
        r <- datasets_append(eng, s)
        notes <- c(notes, r)
      },
      abort_unsupported(paste("PROC DATASETS statement", toupper(s$stmt)), s$line)
    )
  }
  end_modify()
  if (rt_notes_on() && eng$step_notes) {
    log_emit_lines(eng, notes)
  }
  engine_add_listing(eng, lst, step$line, proc = "datasets")
  # (SYSINFO is known after the step only when every member was found)
  invisible(!missing)
}

# RUN-group processing: PROC DATASETS stays active after RUN until QUIT or
# the next step, and each RUN group runs when its RUN (or QUIT) is read
# (code_sink()).  The options of the PROC statement for the RUN group that
# starts at program line `line` (parse_datasets_group()).  Not supported: a
# group after one that stopped with an ERROR, in syntax-check mode, or with
# KILL (which acts at the PROC statement).
engine_datasets_open <- function(eng, line) {
  dd <- eng$dd_proc
  if (isTRUE(eng$syntax_check) || isTRUE(eng$sc_pending)) {
    abort_unsupported("a PROC DATASETS RUN group in syntax-check mode", line)
  }
  if (is.null(dd)) {
    abort_unsupported(
      "a PROC DATASETS RUN group after a RUN group that stopped with an ERROR",
      line
    )
  }
  if (isTRUE(dd$options$kill)) {
    abort_unsupported("PROC DATASETS KILL with more than one RUN group", line)
  }
  dd
}

# PROC DATASETS, active after a RUN group, ends at QUIT (`line`, the line of
# the QUIT statement) or at the next step (`line` NA): the source echo writes
# a blank line there.
engine_datasets_end <- function(eng, line) {
  if (!is.na(line)) {
    log_source_read(eng, line)
  }
  # the NOTE on the pages its CONTENTS statements printed (after QUIT)
  log_printed_note(eng)
  log_open_code(eng)
  log_boundary(eng)
  eng$dd_proc <- NULL
  eng$dd_line <- NULL
  invisible()
}

# APPEND BASE= DATA= (also PROC APPEND): the base keeps its variables and
# attributes; variables only in DATA= are dropped (FORCE), character values
# are truncated to the base length.
datasets_append <- function(eng, s) {
  if (is.null(s$base) || is.null(s$data)) {
    abort_syntax("APPEND requires BASE= and DATA=", s$line)
  }
  bn <- s$base$name
  dn <- s$data$name
  if (length(s$base$options) > 0 || length(s$data$options) > 0) {
    abort_unsupported("data set options in APPEND", s$line)
  }
  if (!exists(dn, envir = eng$session$work, inherits = FALSE)) {
    abort_runtime(ds_missing_text(dn), s$line)
  }
  dd <- get(dn, envir = eng$session$work)
  dm <- eng$session$meta[[dn]]
  notes <- sprintf("NOTE: Appending WORK.%s to WORK.%s.", toupper(dn), toupper(bn))
  if (!exists(bn, envir = eng$session$work, inherits = FALSE)) {
    assign(bn, dd, envir = eng$session$work)
    eng$session$meta[[bn]] <- dm[setdiff(names(dm), c("sortedby", "memlabel"))]
    # APPEND sets _LAST_ to the BASE= data set, new or not
    session_set_last(eng$session, bn)
    return(c(
      notes,
      sprintf("NOTE: BASE data set does not exist. DATA file is being copied to BASE file."),
      sprintf(
        "NOTE: There were %d observations read from the data set WORK.%s.",
        nrow(dd),
        toupper(dn)
      ),
      dataset_note(bn, dd)
    ))
  }
  bd <- get(bn, envir = eng$session$work)
  bm <- eng$session$meta[[bn]]
  extra <- setdiff(dm$vars, bm$vars)
  missing_in_data <- setdiff(bm$vars, dm$vars)
  for (v in intersect(bm$vars, dm$vars)) {
    if (!identical(bm$type[[v]], dm$type[[v]])) {
      if (!s$force) {
        abort_runtime(sprintf("Variable %s not appended because of type mismatch.", v), s$line)
      }
      abort_unsupported("APPEND FORCE with a type mismatch", s$line)
    }
  }
  longer <- Filter(
    function(v) identical(bm$type[[v]], "char") && dm$len[[v]] > bm$len[[v]],
    intersect(bm$vars, dm$vars)
  )
  if ((length(extra) > 0 || length(longer) > 0) && !s$force) {
    abort_runtime(
      "No appending done because of anomalies listed above. Use FORCE option to append these files.",
      s$line
    )
  }
  add <- dd[intersect(dm$vars, bm$vars)]
  for (v in missing_in_data) {
    add[[v]] <- if (identical(bm$type[[v]], "char")) "" else rep(NA_real_, nrow(add))
  }
  add <- add[bm$vars]
  for (v in bm$vars) {
    if (identical(bm$type[[v]], "char")) add[[v]] <- sas_as_char(add[[v]], bm$len[[v]])
  }
  out <- dplyr::bind_rows(bd, add)
  assign(bn, tibble::as_tibble(out), envir = eng$session$work)
  bm$sortedby <- NULL
  eng$session$meta[[bn]] <- bm
  session_set_last(eng$session, bn)
  c(
    notes,
    sprintf(
      "NOTE: There were %d observations read from the data set WORK.%s.",
      nrow(dd),
      toupper(dn)
    ),
    sprintf("NOTE: %d observations added.", nrow(dd)),
    sprintf(
      "NOTE: The data set WORK.%s has %d observations and %d variables.",
      toupper(bn),
      nrow(out),
      ncol(out)
    )
  )
}

# PROC APPEND BASE= DATA= [FORCE]; and PROC DELETE DATA= ...; share the
# DATASETS engine (`origin` tells them apart in syntax-check mode, run.R).
parse_proc_append <- function(p, line) {
  advance(p)
  start <- p$pos
  o <- parse_append_options(p, line, "append")
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  expect_semi(p, "PROC APPEND")
  body <- proc_parse_body(p, "append", function(p, kw, sline) {
    abort_syntax(paste0("Statement ", toupper(kw), " is not valid in PROC APPEND"), sline)
  })
  ir <- append_ir(o, line)
  ir$titles <- body$titles
  ir$opt_text <- opt_text
  ir
}

# The options of PROC APPEND (up to the semicolon).
parse_append_options <- function(p, line, pname) {
  o <- list()
  while (tk_type(p) == "name") {
    k <- tk_low(p)
    if (k %in% c("force", "nowarn")) {
      o[[k]] <- TRUE
      advance(p)
      next
    }
    if (!k %in% c("base", "data", "out", "new") || !is_op(p, "=", 1L)) {
      abort_unsupported(paste0("PROC APPEND option ", toupper(k)), line)
    }
    advance(p, 2L)
    r <- parse_ds_ref(p, if (k %in% c("data", "new")) "input" else "output")
    o[[
      if (k == "out") {
        "base"
      } else if (k == "new") {
        "data"
      } else {
        k
      }
    ]] <- r
  }
  o
}

# The PROC DATASETS step of PROC APPEND options.
append_ir <- function(o, line) {
  if (is.null(o$data)) {
    abort_unsupported("PROC APPEND without DATA= (_LAST_)", line)
  }
  list(
    type = "proc",
    name = "datasets",
    origin = "append",
    line = line,
    options = list(nolist = TRUE),
    stmts = list(list(
      stmt = "append",
      base = o$base,
      data = o$data,
      force = isTRUE(o$force),
      line = line
    )),
    titles = list()
  )
}

parse_proc_delete <- function(p, line) {
  advance(p)
  start <- p$pos
  o <- parse_delete_options(p, line, "delete")
  opt_text <- if (p$pos > start) tok_render(p, start, p$pos - 1L)
  expect_semi(p, "PROC DELETE")
  body <- proc_parse_body(p, "delete", function(p, kw, sline) {
    abort_syntax(paste0("Statement ", toupper(kw), " is not valid in PROC DELETE"), sline)
  })
  ir <- delete_ir(o, line)
  ir$titles <- body$titles
  ir$opt_text <- opt_text
  ir
}

# The options of PROC DELETE (DATA= and its list of data sets).
parse_delete_options <- function(p, line, pname) {
  items <- list()
  while (tk_type(p) == "name") {
    k <- tk_low(p)
    if (k == "data" && is_op(p, "=", 1L)) {
      advance(p, 2L)
      while (tk_type(p) == "name" && !is_op(p, "=", 1L)) {
        r <- parse_ds_ref(p, "input")
        if (!is.null(r$libref)) {
          abort_unsupported("PROC DELETE of a member of a permanent library", r$line)
        }
        items <- c(items, list(list(kind = "name", name = r$name)))
      }
      next
    }
    abort_unsupported(paste0("PROC DELETE option ", toupper(k)), line)
  }
  list(items = items)
}

# The PROC DATASETS step of PROC DELETE options.
delete_ir <- function(o, line) {
  list(
    type = "proc",
    name = "datasets",
    origin = "delete",
    line = line,
    options = list(nolist = TRUE),
    stmts = list(list(stmt = "delete", items = o$items, line = line)),
    titles = list()
  )
}

# The MODIFY statement of PROC DATASETS acts when it is read: when more text
# follows it on its program line, the echo writes the line up to the end of
# the MODIFY statement, then the rest on a line that starts with the number in
# 9 columns and "! ", the text before it written as blanks
# (eng$program$split: the column of that end, by line).  Other layouts are not
# implemented and leave the echo out: a MODIFY statement that does not start
# its line or does not end on it, two on one line, one a macro generated, a
# comment after it.
datasets_modify_split <- function(eng, step) {
  if (!is.null(step$origin)) {
    return(invisible())
  }
  for (s in step$stmts) {
    if (!identical(s$stmt, "modify")) {
      next
    }
    l <- eng$program$lines[s$line]
    if (length(l) != 1L || is.na(l)) {
      next
    }
    tok <- tryCatch(sas_lex(l), error = function(e) NULL)
    k <- if (!is.null(tok)) which(tok$type == "name" & tolower(tok$value) == "modify")
    if (length(k) != 1L || k != 1L) {
      log_echo_omit(eng, "a MODIFY statement of PROC DATASETS that does not start its line")
      next
    }
    semi <- which(tok$type == "semi")
    if (!length(semi)) {
      log_echo_omit(eng, "a MODIFY statement of PROC DATASETS that continues on the next line")
      next
    }
    end <- tok$col[semi[1]]
    rest <- substring(l, end + 1L)
    if (!grepl("\\S", rest)) {
      next
    }
    if (semi[1] == nrow(tok)) {
      log_echo_omit(eng, "a comment after a MODIFY statement of PROC DATASETS")
      next
    }
    log_echo_split(eng, s$line, end)
  }
  invisible()
}
