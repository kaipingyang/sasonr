# Core-only runtime helpers of translated PROC SQL code.

#' Runtime helper: PROC SQL CASE expression.
#'
#' PROC SQL CASE expression.
#'
#' @param ... Alternating conditions and values of a PROC SQL CASE expression: when1, then1, when2, then2, ..., followed by the ELSE value, which is returned if no condition is true.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example examples/sas_rt_sqlcase.R
#' @family internal functions
#' @keywords internal
#' @name sas_rt_sqlcase
NULL


#' Runtime helper: PROC SQL IN list.
#'
#' PROC SQL IN list.
#'
#' @param x Value tested by the IN operator; numeric or character.
#' @param ... List values; the result is 1 if `x` equals any of them (a missing value equals another missing value), else 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example examples/sas_rt_sqlinlist.R
#' @family internal functions
#' @keywords internal
#' @name sas_rt_sqlinlist
NULL


#' Runtime helper: PROC SQL LIKE operator.
#'
#' PROC SQL LIKE operator.
#'
#' @param x Character value tested by LIKE; trailing blanks are ignored.
#' @param pattern LIKE pattern: percent sign matches any sequence of characters, underscore matches exactly one character, other characters match themselves.
#' @param escape Optional single escape character (ESCAPE clause); the character after it in `pattern` is matched literally.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example examples/sas_rt_sqllike.R
#' @family internal functions
#' @keywords internal
#' @name sas_rt_sqllike
NULL


#' Runtime helper: PROC SQL MONOTONIC().
#'
#' PROC SQL MONOTONIC().
#'
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @family internal functions
#' @keywords internal
#' @name sas_rt_sqlmonotonic
NULL
