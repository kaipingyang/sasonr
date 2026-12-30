# The public ODS functions of sasonr.ods, re-exported by the core package.

#' The output of the HTML destination
#'
#' On a result, `sas_ods_html()` gives the procedure output of the result as
#' an HTML document: one table per ODS table, under the titles, the procedure
#' title and the BY lines. Tables go to the HTML destination while it is
#' open: it is open when a program starts, `ODS HTML CLOSE;` closes it and
#' `ODS HTML;` opens it again.
#'
#' On a session it gives what the HTML destination opened by
#' `sas_ods_open(s, "html", file = )` (`ODS HTML FILE=`) received so far,
#' before `sas_ods_close()` writes its file; with no such destination open it
#' is an error.
#'
#' The style sheet is `system.file("css", "sasonr.css", package = "sasonr.ods")`;
#' the document embeds it.
#' @param x A result of `sas_run()`, of a procedure (`sas_proc_means()`),
#'   an ODS table of a program result (`res$ods`), or a session
#'   (`sas_session()`).
#' @param file `NULL`, or a path: the document is written there.
#' @return The document as one string (invisibly when `file` is given).
#' @examples
#' res <- sas_run("
#' data a;
#'   input grp $ x;
#'   datalines;
#' a 1
#' a 2
#' b 4
#' ;
#' run;
#' proc means data=a;
#'   class grp;
#'   var x;
#' run;
#' ")
#' doc <- sas_ods_html(res)
#' substr(doc, 1, 60)
#' @usage sas_ods_html(x, file = NULL)
#' @name sas_ods_html
#' @importFrom sasonr.ods sas_ods_html
#' @export
NULL

#' Append the listing of a procedure to the step's listing, keeping the
#' centring units of both
#' @param ... Listings.
#' @usage sas_rt_lst_c(...)
#' @name sas_rt_lst_c
#' @importFrom sasonr.ods sas_rt_lst_c
#' @export
#' @keywords internal
NULL

#' Write the PUT output of a step to the print file (FILE PRINT)
#'
#' The lines of the step become pages of the listing: each page holds the
#' TITLE lines in force (no blank line after them) and then as many lines as
#' fit in PAGESIZE. The value is the step's listing (page breaks marked); the
#' number of lines is kept for the NOTE
#' `"<n> lines were written to file PRINT."` What is not modelled fails loud:
#' a line longer than LINESIZE, a
#' page that would start or end with a blank line (FOOTNOTE lines:
#' engine_add_listing()).
#' @param lines The PUT lines of the step.
#' @param titles The TITLE lines in force.
#' @param settings The step settings (`linesize`, `pagesize`).
#' @param sink Callback that records the number of written lines (the engine
#'   passes `sas_rt_print_n()`).
#' @usage sas_rt_print_file(lines, titles, settings, sink)
#' @name sas_rt_print_file
#' @importFrom sasonr.ods sas_rt_print_file
#' @export
#' @keywords internal
NULL

#' Register an ODS provider
#'
#' The core package registers its table renderers and its PROC label lookup
#' when it is loaded. This is not a user interface.
#'
#' @param kind The provider kind (`html_template` or `proc_label`).
#' @param name The provider name.
#' @param fn The provider function.
#' @return Invisibly, `fn`.
#' @usage ods_register(kind, name, fn)
#' @name ods_register
#' @importFrom sasonr.ods ods_register
#' @export
#' @keywords internal
NULL
