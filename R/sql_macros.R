# DuckDB temporary macro library for SAS 9.4 scalar functions.
#
# Macros are defined in inst/duckdb/sas_macros.sql and installed on a DuckDB
# connection with sql_macros_install(). sql_macro_registry() lists each macro,
# its SAS function name, argument types and readiness status.

sql_macros_path <- function() {
  path <- system.file("duckdb", "sas_macros.sql", package = "sasonr")
  if (!nzchar(path)) {
    rlang::abort(
      "Could not locate inst/duckdb/sas_macros.sql in package sasonr.",
      class = "sasonr_internal_error"
    )
  }
  path
}

# Split SQL source into top-level semicolon-terminated statements (respecting
# single-quoted string literals and `--` line comments).
sql_macros_split <- function(text) {
  cp <- utf8ToInt(enc2utf8(paste(text, collapse = "\n")))
  n <- length(cp)
  if (n == 0L) {
    return(character())
  }
  stmts <- vector("list", 64L)
  k <- 0L
  start <- 1L
  i <- 1L
  in_str <- FALSE
  in_comment <- FALSE
  while (i <= n) {
    c <- cp[i]
    if (in_comment) {
      if (c == 10L) {
        in_comment <- FALSE
      }
      i <- i + 1L
      next
    }
    if (in_str) {
      if (c == 39L) {
        if (i < n && cp[i + 1L] == 39L) {
          i <- i + 2L
          next
        }
        in_str <- FALSE
      }
      i <- i + 1L
      next
    }
    if (c == 45L && i < n && cp[i + 1L] == 45L) {
      in_comment <- TRUE
      i <- i + 2L
      next
    }
    if (c == 39L) {
      in_str <- TRUE
      i <- i + 1L
      next
    }
    if (c == 59L) {
      chunk <- trimws(intToUtf8(cp[start:(i - 1L)]))
      lines <- strsplit(chunk, "\n", fixed = TRUE)[[1L]]
      body <- trimws(paste(lines[!grepl("^\\s*--", lines)], collapse = "\n"))
      if (nzchar(body)) {
        k <- k + 1L
        if (k > length(stmts)) {
          length(stmts) <- length(stmts) * 2L
        }
        stmts[[k]] <- body
      }
      start <- i + 1L
    }
    i <- i + 1L
  }
  if (k == 0L) {
    return(character())
  }
  vapply(stmts[seq_len(k)], identity, "")
}

#' Install SAS scalar macros on a DuckDB connection
#'
#' Executes the `CREATE OR REPLACE TEMP MACRO` definitions from
#' `inst/duckdb/sas_macros.sql` on `con`, all in one submission.
#'
#' @param con A DBI DuckDB connection.
#' @return `con`, invisibly.
#' @keywords internal
sql_macros_install <- function(con) {
  sql <- readLines(sql_macros_path(), warn = FALSE, encoding = "UTF-8")
  stmts <- sql_macros_split(sql)
  if (length(stmts)) {
    DBI::dbExecute(con, paste0(stmts, ";", collapse = "\n"))
  }
  invisible(con)
}

#' Finalize a DuckDB SAS macro result in R
#'
#' Thin R boundary gate for DuckDB macros that return a struct:
#' - Plain vectors pass through unchanged.
#' - `{value, miss_code}` structs decode SAS special missing codes (such as
#'   `.I` / `.M` from `DIVIDE`) back into IEEE NaN payloads without recomputing.
#' - `{value, invalid}` structs evaluate only the sparse rows flagged
#'   `invalid = TRUE` through the R function layer (`sas_rt_fcall()` /
#'   `sas_fn_*()`), preserving log NOTEs, `_ERROR_` and strict-mode gates
#'   without recomputing valid rows.
#' - Structs carrying both `miss_code` and `invalid` decode `miss_code` first
#'   and then finalize `invalid = TRUE` rows in R.
#'
#' @param fn SAS function name (case-insensitive, e.g. `"DIVIDE"`, `"MDY"`).
#' @param res Result column returned by DuckDB (vector or struct data frame).
#' @param args List of R argument vectors (used only for rows where `invalid`
#'   is `TRUE`).
#' @param .at Optional source location `c(line, col)` for log NOTEs.
#' @param .exact Passed to `sas_rt_fcall()`.
#' @param .len Optional target character length forwarded to functions that
#'   accept `.len` (such as `CAT`, `CATS`, `CATT`, `CATX`).
#' @return A vector of SAS values matching the R function layer.
#' @keywords internal
sql_macro_finalize <- function(
  fn,
  res,
  args = list(),
  .at = NULL,
  .exact = TRUE,
  .len = NULL
) {
  if (!is.data.frame(res)) {
    return(res)
  }
  val <- res$value
  if ("miss_code" %in% names(res)) {
    mc <- res$miss_code
    sp <- which(!is.na(mc) & mc != 1L)
    if (length(sp)) {
      # (rank 0 ._, 2..27 .A-.Z; one subscript for both kinds)
      codes <- c("_", "", LETTERS)[mc[sp] + 1L]
      val[sp] <- sas_missing_vec(codes)
    }
  }
  if (!"invalid" %in% names(res)) {
    return(val)
  }
  inv <- res$invalid
  idx <- which(!is.na(inv) & inv)
  if (!length(idx)) {
    return(val)
  }
  fn_low <- tolower(fn)
  f <- get0(
    paste0("sas_fn_", fn_low),
    envir = asNamespace("sasonr"),
    inherits = FALSE
  )
  if (is.null(f)) {
    rlang::abort(
      paste0("Unknown function '", fn, "' in sql_macro_finalize()."),
      class = "sasonr_internal_error"
    )
  }
  sub_args <- lapply(args, function(a) if (length(a) == 1L) a else a[idx])
  has_len <- !missing(.len)
  fixed <- if (!is.null(fn_policy[[fn_low]])) {
    if (!is.null(.active$session)) {
      rlang::exec(
        sas_rt_fcall,
        fn_low,
        f,
        !!!sub_args,
        .at = .at,
        .exact = .exact
      )
    } else {
      rlang::exec(f, !!!sub_args)
    }
  } else {
    fml <- names(formals(f))
    extra <- list()
    if (!is.null(.at) && ".at" %in% fml) {
      extra$.at <- .at
    }
    if (has_len && ".len" %in% fml) {
      extra$.len <- .len
    }
    rlang::exec(f, !!!sub_args, !!!extra)
  }
  val[idx] <- fixed
  val
}

#' Registry of SAS scalar macros for DuckDB
#'
#' Returns a data frame describing every DuckDB scalar macro in
#' `inst/duckdb/sas_macros.sql`: the SAS function name (`fn`), DuckDB macro name
#' (`macro`), argument types (`arg_types`) and status (`"exact"` or
#' `"pending"`).
#'
#' @return A data frame with columns `fn`, `macro`, `arg_types`, `status`.
#' @keywords internal
sql_macro_registry <- function() {
  data.frame(
    fn = c(
      "MISSING",
      "MISSING",
      "N",
      "NMISS",
      "SUM",
      "SUM",
      "SUM",
      "MIN",
      "MIN",
      "MIN",
      "MAX",
      "MAX",
      "MAX",
      "ABS",
      "INT",
      "FLOOR",
      "CEIL",
      "MOD",
      "SIGN",
      "COALESCE",
      "COALESCEC",
      "UPCASE",
      "LOWCASE",
      "STRIP",
      "TRIM",
      "LEFT",
      "LENGTH",
      "LENGTHN",
      "INDEX",
      "YEAR",
      "MONTH",
      "DAY",
      "QTR",
      "WEEKDAY",
      "MDY",
      "DATEPART",
      "TIMEPART",
      "HOUR",
      "MINUTE",
      "SECOND",
      "FLOORZ",
      "CEILZ",
      "INTZ",
      "DIVIDE",
      "RANGE",
      "MEAN",
      "BAND",
      "BOR",
      "BXOR",
      "BNOT",
      "BLSHIFT",
      "BRSHIFT",
      "IFC",
      "IFC",
      "IFN",
      "IFN",
      "WHICHN",
      "WHICHC",
      "CHOOSEN",
      "CHOOSEC",
      "LARGEST",
      "SMALLEST",
      "ORDINAL",
      "HMS",
      "DHMS",
      "DATEJUL",
      "JULDATE",
      "JULDATE7",
      "TRIMN",
      "RIGHT",
      "LENGTHC",
      "KLENGTH",
      "FIRST",
      "CHAR",
      "REVERSE",
      "REPEAT",
      "COMPBL",
      "DEQUOTE",
      "QUOTE",
      "QUOTE",
      "RANK",
      "BYTE",
      "TRANWRD",
      "TRANSTRN",
      "SUBSTRN",
      "SUBSTRN",
      "CATS",
      "CATT",
      "CAT",
      "CATX",
      "ANYALNUM",
      "ANYALNUM",
      "ANYALPHA",
      "ANYALPHA",
      "ANYDIGIT",
      "ANYDIGIT",
      "ANYLOWER",
      "ANYLOWER",
      "ANYUPPER",
      "ANYUPPER",
      "ANYPRINT",
      "ANYPRINT",
      "ANYPUNCT",
      "ANYPUNCT",
      "ANYSPACE",
      "ANYSPACE",
      "NOTALNUM",
      "NOTALNUM",
      "NOTALPHA",
      "NOTALPHA",
      "NOTDIGIT",
      "NOTDIGIT",
      "NOTLOWER",
      "NOTLOWER",
      "NOTUPPER",
      "NOTUPPER",
      "NOTPRINT",
      "NOTPRINT",
      "NOTPUNCT",
      "NOTPUNCT",
      "NOTSPACE",
      "NOTSPACE",
      "CMISS",
      "CMISS",
      "GCD",
      "LCM",
      "SUBSTR",
      "SUBSTR",
      "KSUBSTR",
      "KSUBSTR",
      "COUNT",
      "COUNT",
      "VERIFY",
      "INDEXC"
    ),
    macro = c(
      "sas_fn_missing_num",
      "sas_fn_missing_chr",
      "sas_fn_n",
      "sas_fn_nmiss",
      "sas_fn_sum",
      "sas_fn_sum",
      "sas_fn_sum",
      "sas_fn_min",
      "sas_fn_min",
      "sas_fn_min",
      "sas_fn_max",
      "sas_fn_max",
      "sas_fn_max",
      "sas_fn_abs",
      "sas_fn_int",
      "sas_fn_floor",
      "sas_fn_ceil",
      "sas_fn_mod",
      "sas_fn_sign",
      "sas_fn_coalesce",
      "sas_fn_coalescec",
      "sas_fn_upcase",
      "sas_fn_lowcase",
      "sas_fn_strip",
      "sas_fn_trim",
      "sas_fn_left",
      "sas_fn_length",
      "sas_fn_lengthn",
      "sas_fn_index",
      "sas_fn_year",
      "sas_fn_month",
      "sas_fn_day",
      "sas_fn_qtr",
      "sas_fn_weekday",
      "sas_fn_mdy",
      "sas_fn_datepart",
      "sas_fn_timepart",
      "sas_fn_hour",
      "sas_fn_minute",
      "sas_fn_second",
      "sas_fn_floorz",
      "sas_fn_ceilz",
      "sas_fn_intz",
      "sas_fn_divide",
      "sas_fn_range",
      "sas_fn_mean",
      "sas_fn_band",
      "sas_fn_bor",
      "sas_fn_bxor",
      "sas_fn_bnot",
      "sas_fn_blshift",
      "sas_fn_brshift",
      "sas_fn_ifc",
      "sas_fn_ifc",
      "sas_fn_ifn",
      "sas_fn_ifn",
      "sas_fn_whichn",
      "sas_fn_whichc",
      "sas_fn_choosen",
      "sas_fn_choosec",
      "sas_fn_largest",
      "sas_fn_smallest",
      "sas_fn_ordinal",
      "sas_fn_hms",
      "sas_fn_dhms",
      "sas_fn_datejul",
      "sas_fn_juldate",
      "sas_fn_juldate7",
      "sas_fn_trimn",
      "sas_fn_right",
      "sas_fn_lengthc",
      "sas_fn_klength",
      "sas_fn_first",
      "sas_fn_char",
      "sas_fn_reverse",
      "sas_fn_repeat",
      "sas_fn_compbl",
      "sas_fn_dequote",
      "sas_fn_quote",
      "sas_fn_quote",
      "sas_fn_rank",
      "sas_fn_byte",
      "sas_fn_tranwrd",
      "sas_fn_transtrn",
      "sas_fn_substrn",
      "sas_fn_substrn",
      "sas_fn_cats",
      "sas_fn_catt",
      "sas_fn_cat",
      "sas_fn_catx",
      "sas_fn_anyalnum",
      "sas_fn_anyalnum",
      "sas_fn_anyalpha",
      "sas_fn_anyalpha",
      "sas_fn_anydigit",
      "sas_fn_anydigit",
      "sas_fn_anylower",
      "sas_fn_anylower",
      "sas_fn_anyupper",
      "sas_fn_anyupper",
      "sas_fn_anyprint",
      "sas_fn_anyprint",
      "sas_fn_anypunct",
      "sas_fn_anypunct",
      "sas_fn_anyspace",
      "sas_fn_anyspace",
      "sas_fn_notalnum",
      "sas_fn_notalnum",
      "sas_fn_notalpha",
      "sas_fn_notalpha",
      "sas_fn_notdigit",
      "sas_fn_notdigit",
      "sas_fn_notlower",
      "sas_fn_notlower",
      "sas_fn_notupper",
      "sas_fn_notupper",
      "sas_fn_notprint",
      "sas_fn_notprint",
      "sas_fn_notpunct",
      "sas_fn_notpunct",
      "sas_fn_notspace",
      "sas_fn_notspace",
      "sas_fn_cmiss_num",
      "sas_fn_cmiss_chr",
      "sas_fn_gcd",
      "sas_fn_lcm",
      "sas_fn_substr",
      "sas_fn_substr",
      "sas_fn_ksubstr",
      "sas_fn_ksubstr",
      "sas_fn_count",
      "sas_fn_count",
      "sas_fn_verify",
      "sas_fn_indexc"
    ),
    arg_types = c(
      "DOUBLE",
      "VARCHAR",
      "DOUBLE[]",
      "DOUBLE[]",
      # SUM, MIN and MAX: two and three arguments without LIST values first
      "DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE, DOUBLE",
      "DOUBLE[]",
      "DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE, DOUBLE",
      "DOUBLE[]",
      "DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE, DOUBLE",
      "DOUBLE[]",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE, DOUBLE",
      "DOUBLE",
      "DOUBLE[]",
      "VARCHAR[]",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR, VARCHAR",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE, DOUBLE, DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE, DOUBLE",
      "DOUBLE[]",
      "DOUBLE[]",
      "DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE",
      "DOUBLE",
      "DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE",
      "DOUBLE, VARCHAR, VARCHAR",
      "DOUBLE, VARCHAR, VARCHAR, VARCHAR",
      "DOUBLE, DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE, DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE[]",
      "VARCHAR, VARCHAR[]",
      "DOUBLE, DOUBLE[]",
      "DOUBLE, VARCHAR[]",
      "DOUBLE, DOUBLE[]",
      "DOUBLE, DOUBLE[]",
      "DOUBLE, DOUBLE[]",
      "DOUBLE, DOUBLE, DOUBLE",
      "DOUBLE, DOUBLE, DOUBLE, DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "DOUBLE",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR",
      "VARCHAR, VARCHAR",
      "VARCHAR",
      "DOUBLE",
      "VARCHAR, VARCHAR, VARCHAR",
      "VARCHAR, VARCHAR, VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR, DOUBLE, DOUBLE",
      "VARCHAR[]",
      "VARCHAR[]",
      "VARCHAR[]",
      "VARCHAR, VARCHAR[]",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "VARCHAR",
      "VARCHAR, DOUBLE",
      "DOUBLE[]",
      "VARCHAR[]",
      "DOUBLE[]",
      "DOUBLE[]",
      "VARCHAR, DOUBLE",
      "VARCHAR, DOUBLE, DOUBLE",
      "VARCHAR, DOUBLE",
      "VARCHAR, DOUBLE, DOUBLE",
      "VARCHAR, VARCHAR",
      "VARCHAR, VARCHAR, VARCHAR",
      "VARCHAR, VARCHAR[]",
      "VARCHAR, VARCHAR[]"
    ),
    status = rep("exact", 134L),
    stringsAsFactors = FALSE
  )
}
