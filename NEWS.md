# sasonr (development version)

## sasonr 0.1.3.9003

* With `options(sasonr.strict = FALSE)`, a function that is not yet
  established for WHERE expressions gives a warning and runs again, as before
  0.1.3.9001; only functions that are not accepted in WHERE expressions stop
  with an error. The ANY* and NOT* character functions stop with an error in a WHERE
  expression when the start position is 1e300 or larger in magnitude. More
  functions are accepted in WHERE expressions in strict mode, among them
  PUT, PUTN, INPUT, UPCASE, LOWCASE, COMPRESS, COUNT, SUM, YRDIF, LARGEST and
  the ANY* and NOT* functions.

## sasonr 0.1.3.9002

* Breaking: the internal arithmetic aliases `sas_rt_arith()`, `sas_rt_div()`,
  `sas_rt_pow()` and `sas_rt_neg()` are removed. Translated scripts from
  0.1.0–0.1.2 that still call them must be regenerated or changed to the
  public operators `sas_add()`, `sas_sub()`, `sas_mul()`, `sas_div()`,
  `sas_pow()` and `sas_neg()`.
* MEDIAN and PCTL: when the mean of two values overflows, a DATA step
  gives the invalid-argument NOTE and a missing value, and a WHERE expression
  stops with an error. LARGEST and SMALLEST keep the sign of a zero result.
  An invalid hexadecimal string constant is a compile error of its step and
  the following steps run. MEDIAN and PCTL are accepted in WHERE expressions
  again.

## sasonr 0.1.3.9001

* With `options(sasonr.strict = FALSE)`, a function that sasonr does not
  support in a WHERE expression now stops with an error instead of running;
  the default strict mode already did.
* The function and format registry is updated: more functions and formats
  are marked as supported for part of their argument domain, and under
  strict mode the arguments outside that domain stop with an error.
  MEDIAN, PCTL, LARGEST and COUNT are no longer accepted in a WHERE
  expression.

## sasonr 0.1.3.9000

* DATA steps that read with WHERE= / FIRSTOBS= / OBS= data set options or
  have a WHERE statement now translate to the declared `sas_data_step()`
  form: the condition and the row window are arguments of
  `sas_dataset()`, e.g. `set = sas_dataset("adsl", where =
  sas_expr("saffl = 'Y'"))`. A WHERE expression that cannot be written
  back as the same condition keeps the previous form.

# sasonr 0.1.3

### Translated DATA steps

* More DATA steps translate to the declared `sas_data_step()` form instead of
  a function of WORK: SET from a data set in another library (`set =
  "sdtm.ex"`), SET with several data sets (with IN= and BY, including FIRST.
  and LAST.), the data set options KEEP=, DROP= and RENAME= (including
  numbered ranges such as `keep = c1-c3`), and an output data set in another
  library. Stored formats, labels and lengths of the inputs are
  kept, also when a step reads and replaces the same data set.
* `sas_translate()` and `sas_script()` stop with an error for DATALINES in a
  DATA step that a macro generates; `sas_run()` is unchanged.

## sasonr 0.1.2.9000

### PROC steps in translated scripts

* TITLE and FOOTNOTE statements inside a PROC step become `sas_title()` and
  `sas_footnote()` calls before the step instead of keeping the whole step as
  SAS text.
* `sas_proc_copy()` is a procedure form used inside `sas_proc_step()`; members
  of WORK are copied as data, other members as files.
* `sas_proc_report()` is a procedure form with `sas_report_column()`,
  `sas_report_define()`, `sas_report_break()`, `sas_report_compute()` and
  `sas_report_line()`. Breaking: the arguments `break_` and `rbreak_` are now
  `breaks` and `rbreaks`.
* When PROC TRANSPOSE creates columns whose names are known only when the step
  runs, later steps check the expected columns and stop with an error if they
  are not there. TRANSPOSE ID column names follow the ID values.

### Macro facility

* Autocall: an undefined macro is looked up as `<name>.sas` in the SASAUTOS
  directories in order; the member's macros are compiled, its statements
  outside macro definitions run on the first call only, and the called macro
  runs. MRECALL repeats the search; NOMAUTOSOURCE turns it off. Catalog
  libraries, filerefs and statements outside a macro definition in a member
  are not supported and stop with an error.
* CALL SYMDEL deletes a global macro variable; `'NOWARN'` suppresses the
  warning for one that does not exist. New `sas_macro_symdel()` does the same
  from R.
* `%SYSFUNC(OPEN())`, `ATTRN()` (NOBS, NVARS), `VARNUM()` and `CLOSE()` work on
  members of WORK and of assigned librefs; only the member's metadata is read.
* An open-code `%PUT` resolves macro references (`&&var&i`, `&x.suffix`,
  macro calls) with the macro processor, so variables set by `INTO:` or
  CALL SYMPUTX before it no longer warn.
* CALL SYMPUT and SYMPUTX write to the right symbol table inside macros, and a
  macro with `%GOTO` but no `%label:` is a compile-time ERROR.

### Operators and helpers

* `sas_and()` and `sas_or()` accept a zero-argument function as the right
  operand; it is evaluated only on the rows where the left operand does not
  decide the result. Unary minus in translated code is `sas_neg()`.
* The function layer reads session settings (strict mode, precision,
  MISSING=, YEARCUTOFF) through settings registered by the session; without a
  session the documented defaults apply, the same as in a fresh session.

### PROC FREQ

* ODS OUTPUT tables of PROC FREQ (one-way and cross tabulations, chi-square
  statistics) are available in `res@ods` and through `sas_ods_output()`.

### Macro trace lines do not re-resolve local parameters

* `sas_macro_put()` takes `resolve`; the translated script passes `FALSE` for
  MPRINT/MLOGIC/SYMBOLGEN and macro-generated `%PUT` trace lines, which are
  already rendered. A nested macro's local parameter no longer emits a
  spurious `Apparent symbolic reference ... not resolved` warning under
  SYMBOLGEN.

### Deep arithmetic uses temporary columns

* Generated arithmetic deeper than 40 nested arithmetic calls is split into
  dot-prefixed temporary columns (`.t1`, `.t2`, ...); shallow expressions stay
  inline. The temporary columns are helper columns: they do not enter the
  output data set or the PDV-visible variable list. The split keeps the
  arithmetic helper calls and their `.at` places.

### Generated code stays within 80 columns

* `cg_format()` now breaks a long named argument or assignment after its `=`
  when the first line would exceed the 80-column width; the adlb script's
  widest generated line falls from 81 to 80 columns. No per-program special
  case is used.

### Macro functions reuse the DATA step functions

* `%UPCASE`/`%LOWCASE` (and their Q forms), `%INDEX` and `%SCAN` now call
  `sas_fn_upcase()`, `sas_fn_lowcase()`, `sas_fn_index()` and
  `sas_fn_scan()`. `%SCAN` uses the documented ASCII default delimiter list;
  `%LENGTH` counts bytes; `%DATATYP` follows the documented lexical rule;
  `%VERIFY` with an empty argument writes its macro ERROR and continues with
  an empty value. Unmasked `%UPCASE`/`%LOWCASE`/`%LEFT`/`%TRIM`/`%CMPRES`
  results that would be rescanned (an unmasked `&`, `%` or `;`) and
  `%DATATYP` with more than one argument fail loud rather than return a
  quiet value.
* New `sas_macro_eval()` and `sas_macro_evalf()` evaluate `%EVAL` and
  `%SYSEVALF` expressions from a session; open-code `%LET` and `%PUT` with a
  whole `%EVAL`/`%SYSEVALF` value use them in the translated script.

### CALL SORTN / SORTC / MISSING on whole columns

* `sas_call_sortn()`, `sas_call_sortc()` and `sas_call_missing()` are the
  CALL routines on whole columns: tibbles whose columns are the arguments
  (sorted per row, or set to missing), for use inside `dplyr::mutate()`.
  `sas_rt_sort_values()` (internal) is removed.

* Breaking: `sas_options()` and `sas_title()` take R arguments instead of
  SAS text, and the new verbs `sas_footnote()` and `sas_libname()` join
  them. System options are named by their full lower-case SAS names; an
  option that is on or off takes `TRUE` or `FALSE`:
  `sas_options(s, center = FALSE, linesize = 100, missing = "-")`.
  `sas_title(s, "Demographics", n = 2)` sets a title line,
  `sas_title(s, n = 3)` clears it, and a named vector justifies the pieces:
  `sas_footnote(s, c(left = "Program", right = "Page"))`. Macro references in
  the text are resolved when the call runs; `.resolve = FALSE` keeps the text
  as written. `sas_libname(s, "sdtm", "path", access = "readonly")` assigns a
  libref. Translated scripts write these calls; statements with other
  options stay in `sas_global()`. To migrate, replace
  `sas_options(s, "nocenter ls=100")` with
  `sas_options(s, center = FALSE, linesize = 100)` and
  `sas_title(s, "'T'", n = 2)` with `sas_title(s, "T", n = 2, .resolve = FALSE)`.

* The script of `sas_script()` has the attribute `gaps`, a data frame of the
  steps it keeps as SAS text (`kind`, `name` and the SAS `line`):
  `attr(sas_script(sas_translate(code)), "gaps")`.

* A script from `sas_script()` now sets the global macro variables that macro
  code set on a line it runs as translated R code: a macro call inside a
  translated step, a macro that generates steps, or open code that shares
  its line with a step. Before, a later step or macro statement of the
  script did not see such a variable. The new session verb
  `sas_macro_let()` sets them: `s |> sas_macro_let(g = "hello")`.

* Every SAS function `sas_fn_*()` takes the argument `.at`, the source
  position `c(line, column)` of the call, which places its log NOTEs.
  Translated code sets it, so scripts call `sas_fn_hms(h, m, s, .at = ...)`
  directly instead of through a run-time helper. Leave it `NULL` when you
  write code by hand.

* Breaking: a procedure result is now an S7 object with two properties:
  `res@out` (the OUT= and OUTPUT data sets, as before) and `res@ods` (its ODS
  tables as ODS OUTPUT data sets, named as SAS names them, for example
  `res@ods$Summary`; `names(res@ods)` lists them; the tables of one name are
  stacked). The result is self-contained: it works after its session is
  closed. `sas_ods_output(res)` is removed; use `res@ods`. The
  `match_all = TRUE` form of it is removed as well.

* Breaking: the session verb `sas_ods_output_to()` is renamed
  `sas_ods_output()`, after the ODS OUTPUT statement:
  `s |> sas_ods_output(OneWayFreqs = "t")`. Table names match in any case.
  To migrate, replace `sas_ods_output_to(` with `sas_ods_output(`.

* Library members stored as uncompressed `.sas7bdat` files are read by the
  package's own reader, several times faster for large members.
  Compressed files and files it does not handle are read as before.
  `options(sasonr.sas7bdat_reader = "haven")` turns the reader off.

* `sas_char()`, `sas_num()`, `sas_attrs()`, `sas_symput()` and `sas_symputx()`
  have their own help pages with examples (`?sas_attrs`, `?sas_symputx`), in
  the "Steps and the SAS language" block of the Reference.

* Breaking (owner, 2026-12-22): the macro-variable interface is one `sas_macro_*`
  family: `sas_symget()` is now `sas_macro_symget()`, `sas_symget_num()` is
  `sas_macro_symget_num()`, `sas_symput()` is `sas_macro_symput()` and
  `sas_symputx()` is `sas_macro_symputx()` (no aliases); the scripts generated
  by `sas_translate()` call the new names.  The other CALL routines are
  `sas_call_<name>()`.

* New macro functions and statements: `%VERIFY` (autocall macro; the position of the first character of
  the source that is not in the excerpt, 0 when all are there), `%QCMPRES`,
  `%SYSGET` (a host environment variable; a warning when it is not defined),
  `%SYSMEXECDEPTH` and `%SYSMEXECNAME` (the macro call depth, 0 in open
  code; the name of the macro at a level, `OPEN CODE` for level 0), and the
  macro statement `%SYSMACDELETE`.

* `%PUT _USER_`, `%PUT _LOCAL_`, `%PUT _GLOBAL_`, `%PUT _AUTOMATIC_` and
  `%PUT _ALL_` list the macro variables, one per line, `<scope> <NAME>
  <value>`: local tables from the innermost macro out, then the global
  table, then the automatic variables, each sorted by name. `%PUT` prints a
  value with its macro quoting removed.

* A `%PUT` line longer than LINESIZE is broken: after
  the last blank within the first LINESIZE columns (the blank ends the line),
  or at LINESIZE when there is no blank; the next line starts in column 1.

* `%SYSFUNC(EXIST(...))` works: the EXIST registry row now lists the `%SYSFUNC`
  context (the function already ran there; it looks at the WORK members after
  the steps before it, `PROC DATASETS` DELETE groups included).
  `%SYSFUNC(EXIST(..., gen))` still fails loud.
* Data lines that a macro generates stop the DATA step and the macro: the
  ERROR, the data set the stopped step leaves (0 observations,
  the variables compiled so far), `ERROR: The macro NAME will stop executing.`,
  the rest of the macro body skipped and syntax-check mode from the next step
  on.
* An unresolved macro call at the start of a DATA step statement writes the
  macro processor's WARNING and then `ERROR 180-322: Statement is not valid or
  it is used out of proper order.` at the `%` (the step stops and leaves its
  data sets with the variables compiled so far, and syntax-check mode starts).
* An empty `%EVAL` expression or `%IF` condition writes SAS's
  `ERROR: %EVAL function has no expression to evaluate, or %IF statement has no
  condition.` (a `%SYSEVALF` without an expression:
  `ERROR: %SYSEVALF function has no expression to evaluate.`); in open code the
  value is empty, inside a macro the macro stops.
* `CALL EXECUTE` with a numeric argument converts it with BEST12. (right-aligned
  12 columns; the conversion NOTE gives the place of the argument), and a line
  that CALL EXECUTE generated that is not a DATA or PROC step is SAS's
  `NOTE: Line generated by the CALL EXECUTE routine.`, its echo with the marker
  under the first token, and `ERROR 180-322: Statement is not valid or it is
  used out of proper order.`.  An undefined `%NRSTR`-masked macro entry gives
  the WARNING and then the call itself as that generated line.
* An unresolved macro call at the start of an open-code statement is SAS's
  WARNING and the text goes to the compiler (ERROR 180-322), also when the call
  is not followed by `;` or arguments; a second 180-322 in the same open code
  is handled, and a PROC step after such an ERROR runs (when it stops with an
  ERROR the syntax-check NOTE follows the stopped NOTE).  A 180-322 of a
  statement that starts inside its program line echoes the text before the
  statement and then the statement on a `!` line with its marker.
* A macro-time `%EVAL` / `%IF` error is SAS's ERROR and the program goes on:
  `A character operand was found in the %EVAL function or %IF condition where
  a numeric operand is required. The condition was:` with the condition on its
  own continuation line (the resolved `%EVAL` argument, or the raw `%IF`
  condition), `Operand missing for IN operator in argument to %EVAL function.`
  and `Required operator not found in expression: ...`. In open code the
  expression is empty (`%put 1 %eval(...)` still prints `1`); inside a macro,
  `ERROR: The macro NAME will stop executing.` follows the statement's `%PUT`
  output and the macro stops. An IN list that starts with a minus sign
  (`-1 in -1 0`) gives the character-operand ERROR.
* `%GOTO`, `%RETURN`, `%ABORT` and `%label:` work inside macros. `%GOTO label`
  (also a computed label, `%goto &target`) jumps to `%label:` anywhere in the
  same macro, `%RETURN` ends the macro, and `%ABORT` ends it with
  `ERROR: Execution terminated by an %ABORT statement.`. A label that is not
  defined writes SAS's two ERRORs and stops the macro; the program goes on.
  In open code the three statements write SAS's "not valid in open code" ERROR
  and the program goes on. `OPTIONS MLOGIC` traces `%GOTO NAME (label resolves
  to NAME).` and `%ABORT ...`; `%ABORT CANCEL` still fails loud.

* NOTE places in macro-generated text are written with the line of the
  outermost call and the column in the macro's definition text: comments and
  `%LET` statements (and the white space after them) are not part of the text,
  a leading white space run counts as one blank, and later lines keep their
  indentation.  The text starts at the call's column when only blanks precede
  the call on its line (1 otherwise); a token must fit in 255 columns, a piece
  ends after the last token that fits and the next piece starts in column 1 at
  the character after it.  Places are ordered by line, then by their piece and
  offset in the definition text (the same (line, column) can appear twice after
  wrapping); the invalid-argument NOTE of a function call in generated text
  gives its reported column too.  Program text after a macro call on the same
  line keeps its program column: the "NOTE place on a line with macro
  references" unsupported error is gone for these places (a conversion NOTE on
  such a line still fails loud).

# sasonr 0.1.2

* The site has a new menu, "Function families": an overview of how the
  exported functions are organised, and one article each for running and
  sessions, the steps of a script, the SAS language in R code, SAS functions,
  formats and informats, and ODS destinations. The Reference index is grouped
  in the same families.

* Breaking: the SAS functions are renamed from `sas_f_<name>()` to
  `sas_fn_<name>()` (for example `sas_f_substr()` is now `sas_fn_substr()`),
  so they read apart from the formats `sas_fmt_*()`. The run-time helpers of
  translated PROC SQL code are renamed from `sas_f_sql*()` and
  `sas_f_cvt_*()` to `sas_rt_sql*()` and `sas_rt_cvt_*()`. The old names are
  removed. To migrate, replace `sas_f_` with `sas_fn_` in your code, or
  translate the SAS program again.

* Breaking: PROC SORT has a procedure form like the other procedures.
  `sas_proc_sort(df, by = ...)` sorts a data frame and returns it, and the
  step of a session is `sas_proc_step(s, sas_proc_sort(data = "a", out =
  "b", by = ...))`. `sas_sort_df()` is removed. To migrate, replace
  `s |> sas_proc_sort(...)` with `s |> sas_proc_step(sas_proc_sort(...))`
  and `sas_sort_df(df, by = c("a", "b"))` with `sas_proc_sort(df, by = c(a,
  b))` (DESCENDING: `desc(b)`; switches such as `nodupkey = TRUE` are
  arguments of `sas_proc_sort()`).

* Breaking: `sas_proc()` is removed; `sas_deferred()` is the one call that
  runs a step from its SAS text, and scripts write it for PROC steps that
  have no R call. To migrate, replace `sas_proc(s, .sas_src = ...)` with
  `sas_deferred(s, .sas_src = ...)`.

* Breaking: `sas_step()` is no longer exported. `sas_data_step()` collects
  what the stages of its function record after the function returns; remove
  `|> sas_step()` at the end of the function.

* Breaking: `sas_run()` takes the program from a file with `file =`
  (`sas_run(file = "prog.sas")`, read as UTF-8 text); `file` is its second
  argument, so `work`, `level`, `on_error` and `session` must be named.
  `sas_session()` takes `file =` as its second argument, before `log`
  (the program file of the session; `log` must be named).

* Breaking: the output accessors are named after the ODS destinations.
  `sas_listing()` is now `sas_ods_listing(x, file = NULL)`, `sas_html()` is
  now `sas_ods_html(x, file = NULL)` and `sas_tables()` is now
  `sas_ods_output()`. The old names are removed. To migrate:

  | old | new |
  |---|---|
  | `sas_listing(x)` | `sas_ods_listing(x)` |
  | `sas_html(x, file)` | `sas_ods_html(x, file)` |
  | `sas_html(x, log = TRUE)` | `sas_ods_html(x)` and `sas_log(x, "html")` |
  | `sas_tables(res)` | `sas_ods_output(res)` |
  | `sas_out(res, "m")` | `res@out$m` |
  | `sas_out(res)` | `res@out[[1]]` |
  | `sas_stats_output(...)` | `sas_means_output(...)` (PROC MEANS and SUMMARY), `sas_univariate_output(...)` (PROC UNIVARIATE) |

  On a session, `sas_ods_listing()` gives the listing so far and
  `sas_ods_html()` gives what the HTML destination opened by
  `sas_ods_open(s, "html", file = )` received so far (an error when none is
  open). `sas_ods_output()` takes a procedure result only: in a session the
  ODS OUTPUT data sets are WORK data sets. `sas_ods_listing()` writes the
  lines to `file` when given.

* Breaking: `sas_out()` is removed. The OUTPUT data sets of a procedure
  result are its property `res@out`: a named list of tibbles, named by the
  data set in lower case. sasonr now needs R 4.3.0 or later.

* `sas_summary_output()` and `sas_summary_options()` are the same functions
  as `sas_means_output()` and `sas_means_options()`; translated PROC SUMMARY
  steps use them.

* Breaking: `sas_by_first()` and `sas_by_last()` are renamed to
  `sas_first()` and `sas_last()` (the SAS variables FIRST. and LAST.). The
  old names are removed; replace them in your code, or translate the SAS
  program again.

* Breaking: run-time helpers of translated code move to public functions.
  A conditional LAG or DIF call is now `sas_fn_lag(x, n, .when = cond)` and
  `sas_fn_dif(x, n, .when = cond)` (was `sas_rt_lag_on()` and
  `sas_rt_dif_on()`); a RETAIN variable set under conditions is now
  `sas_retain(values, .when =, .init =)` (was `sas_rt_carry()`). The values
  are the same. Scripts that call the old names must be translated again.

* Breaking: the run-time helpers of earlier versions are removed: the
  forwarders `sas_rt_eq()`, `sas_rt_ne()`, `sas_rt_lt()`, `sas_rt_le()`,
  `sas_rt_gt()`, `sas_rt_ge()`, `sas_rt_cmp_trunc()`, `sas_rt_in()`,
  `sas_rt_between()`, `sas_rt_true()`, `sas_rt_not()`, `sas_rt_and()`,
  `sas_rt_or()`, `sas_rt_concat()`, `sas_rt_max_op()`, `sas_rt_min_op()`,
  `sas_rt_first()`, `sas_rt_last()`, `sas_rt_lag_vec()`, `sas_rt_char()`,
  `sas_rt_rtrim()`, and the stubs `sas_rt_iter_run()`, `sas_rt_iter_done()`,
  `sas_rt_iter_read()`, `sas_rt_rows()`, `sas_rt_read_row()`,
  `sas_rt_merge_read()`, `sas_rt_delete()` and `sas_rt_return()`. Use the
  public functions they forwarded to (`sas_eq()`, `sas_true()`,
  `sas_first()`, `sas_fn_lag()`, `sas_as_char()` ...), or translate the SAS
  program again.

* New step verbs for the ODS statements of a script: `sas_ods_open()`
  (`ods listing;`, `ods html file=...;`, `ods rtf file=...;`),
  `sas_ods_close()` (`ods html close;`, `ods _all_ close;`),
  `sas_ods_output_to()` (`ods output Summary=m;`) and `sas_ods_proclabel()`
  (`ods proclabel '...';`). `sas_script()` writes these calls instead of
  `sas_global()` with the SAS text. An HTML or RTF file is still written
  when its destination closes.

* `ODS RESULTS ON|OFF`, `ODS RESULTS=ON|OFF`, `ODS RESULTS` and
  `ODS NORESULTS` are accepted and change no output; a script has no call
  for them. `ODS PROCLABEL 'text'` is accepted: it names the next procedure
  step in the contents of `sas_results()`.

* Translated scripts are flatter for nested IF statements. An ELSE IF chain
  whose branches are assignments or DO blocks of assignments is one
  `sas_if_else()` call with a data frame branch per condition. The
  conditions of IF-THEN DO blocks nested three deep or more are one
  `sas_if_else()` chain instead of one call per level, so a script with
  deeply nested blocks still runs on its own. Translating and running such
  steps takes time in proportion to their size.

* `sas_if_else()` with an `.else` that is itself a `sas_if_else()` call runs
  the two as one chain, so deep nestings of the call run in linear time.

## sasonr 0.1.1.9047

Internal changes only.

## sasonr 0.1.1.9046

* `sas_expr()` works inside dplyr verbs:
  `dplyr::filter(df, sas_expr("x < 1 and sex = 'F'"))` keeps the rows where
  the SAS condition is true, and `dplyr::mutate(flag = sas_expr("aval >
  base"))` gives its SAS value (1 or 0). Grouped data and the branches of
  `sas_if_else()` and `sas_select()` see their own rows. The text is parsed
  once. Printing a `sas_expr()` object shows its text and, where it has
  one, the plain R form that gives the same result.

  Translated conditions that would need two or more nested helpers are
  written as `sas_expr("...")` (`dplyr::filter(sas_expr("x > y"))` instead
  of `dplyr::filter(sas_true(sas_gt(x, y)))`); a condition with a plain R
  form, or with one helper, is written as before.

* `sas_data_output()` covers the OUTPUT statement of the procedure form of
  the DATA step:
  - Several calls may write to the same data set, with `dplyr::mutate()`
    stages between them (`output; trtn = 4; output;`). The rows come out in
    the order of the DATA step: by input row, then in the order of the calls.
  - `name` takes several data sets; without `name` the rows go to every data
    set of `data`, as `OUTPUT;`.
  - New `rename = c(new = "old")`, as RENAME and RENAME=. `keep`, `drop`,
    `rename` and `attrs` may be lists named by data set.
  - A function that calls `sas_data_output()` nowhere writes every row it
    returns to every data set of `data` (the implicit output). `sas_step()`
    at the end of the function is no longer needed.
  - Columns whose names start with a dot are helper columns and never go
    out.

  Translated DATA steps with OUTPUT statements, several output data sets,
  RENAME or KEEP=/DROP=/RENAME= on their outputs are now written in this
  form. An IF condition whose variables the step assigns before the
  condition is used is kept once in a column named after it (`.if_x_pos`);
  any other is written where it is used. The script no longer ends the
  step's function with `sas_step()`.

* New `sas_if_else(c1 ~ v1, c2 ~ v2, .else = v)` and `sas_select()`, named
  after the IF-THEN/ELSE statement and the SELECT group. Each condition is
  evaluated only on the rows no earlier branch took, with SAS truth, and
  each value only on the rows of its branch.
  - For an IF statement without ELSE, `.else` is the variable itself
    (`x = sas_if_else(c ~ v, .else = x)`): the rows no branch takes keep
    its value. Without `.else` such rows are an error.
  - `sas_select(c1 ~ v1, ..., .otherwise = v)` takes WHEN conditions;
    `sas_select(.x = expr, 1 ~ v1, c(2, 3) ~ v2, .otherwise = v)` takes WHEN
    values (shaped like `dplyr::case_match()`), compared with the SELECT
    expression `.x` under the SAS rules
    (blank padding for character values, missing values by kind). Without
    `.otherwise`, a row that no branch takes is an error of class
    `sasonr_select_unmatched` ("Unsatisfied WHEN clause and no OTHERWISE
    clause").
  - A branch whose value is a data frame (`tibble::tibble(a = 1, b = a + 1)`)
    assigns several variables, as a DO block; call the helper without a
    name in `dplyr::mutate()`. A variable that a branch does not assign
    keeps its value; `.else = tibble::tibble(a = a, b = b)` keeps them all.

  Translated DATA steps write IF / ELSE statements and guarded assignments
  with `sas_if_else()`, SELECT groups with `sas_select()` and IF-THEN DO
  blocks of assignments with data-frame branches, without function
  literals; the internal `sas_rt_if()` is removed.

* Breaking: `sas_if(cond, then, else)` is removed. Write
  `sas_if_else(cond ~ then, .else = else)` instead.

* In a filter condition (the WHERE statement and WHERE=, a subsetting IF
  outside IF and DO blocks) translated code writes a comparison of a
  numeric variable with a number other than 0 as an R operator, with the
  missing-value rule written out: `x > 65`, `x < 1 | is.na(x)`,
  `x != 65 | is.na(x)`. Other comparisons keep `sas_eq()` and the other
  comparison functions. WHERE conditions are written without `sas_true()`,
  and the minus of a number constant is written as the negative number.

* Comparison operators (`sas_eq()` and the others) take a number below the
  smallest normal number as 0 when the other operand is a number that is
  not one (before: not supported); two such numbers compared with each
  other are still not supported.

## sasonr 0.1.1.9045

Internal changes only.

## sasonr 0.1.1.9044

* `sas_script(log = "none")` writes a shorter script: PROC steps, OPTIONS
  and TITLE statements without their SAS text (a comment names their
  program lines), and DATA step code without the line and column arguments
  of its log messages. A DATA step's code no longer calls a function that
  only records the observations read for the log, in either form; the
  "There were N observations read" NOTE comes from the reading code itself.

* The R code of `sas_translate()`, `sas_run()$translation` and
  `sas_script()` is laid out as the `air` formatter writes it (line width
  80, indent 2), every line of it:
  * Function literals, parentheses, unary operators, indexes, conditions and
    constant vectors and lists are broken like calls; a function body that
    spans lines is written in braces.
  * The code of `PROC SORT`, `PROC FORMAT` and the procedures with a
    procedure form is built as R code and laid out the same way;
    `sas_sort_df()` calls leave out the arguments equal to their defaults.
  * A character constant padded with a long run of blanks is written as
    `sas_as_char("", 200L)`.
  * The SQL text of `sas_proc_sql()` in a script has one clause per line;
    long select lists, conditions, `CASE` expressions and queries in
    parentheses break over lines. Keyword case, literals and comments are
    kept as written.

* `sas_translate()` translates more of a program before it runs:
  * A table made by `PROC SQL` `CREATE TABLE ... AS` gets its variables,
    types, lengths, formats and labels from the query, so the steps that
    read it are translated. The layout of a member of a permanent library
    that the query reads comes from the header of its file. A character
    column whose length `PROC SQL` takes from the values has no layout
    before the run: only the steps that read it stay SAS text.
  * A macro variable set by `SELECT ... INTO :` keeps only the steps whose
    text reads it as SAS text, in a `sas_deferred()` call; the steps after
    them are translated. A `%IF` or `%DO` that reads it keeps the rest of
    the program as SAS text, as before.
  * When the program runs, a table made by `CREATE TABLE ... AS` is checked
    against the layout planned from its query; a difference stops with an
    internal error.
  * The `OUT=` data sets of `PROC FREQ` `TABLES` requests (with `OUTCUM`,
    `OUTPCT`, `BY` and data set options) and the data set of its `OUTPUT`
    statement get their variables before the run, so the steps that read
    them are translated. The run checks each of them against that layout.
  * A DATA step that uses a macro variable set by `SELECT ... INTO :` as a
    value is translated: in an ARRAY initial value list or an IN list the
    script reads the numbers with the new `sas_symget_num()`, and a
    double-quoted string is built with the new `sas_symget()`
    (`paste0("Placebo (N=", sas_symget("n1"), ")")`). The step's SAS text
    in the script keeps the reference (`sas_src(macro = TRUE)`) and is
    resolved when the script runs. A value that the step did not assume (not
    numbers, another number of values) stops with an "unsupported" error.
    Other uses still keep the step as SAS text.
  * `sas_translate()` no longer stops on a log whose page headers it cannot
    place under a finite `PAGESIZE=`: a translation writes no log pages; the
    script's run pages its log.

* Breaking: `sas_script(tidy = )` is removed. A script has one code form:
  the step verbs on a session. `sas_script(x, log = "none")` writes the same
  code in a session made by the new `sas_session(log = "none")`, which writes
  no step NOTEs and no log page headers; `tidy =` stops with an error that
  names it. The tidy form read a data set of a library as an R variable
  that does not exist (`sdtm.ex |> ...`); that form is gone.

* `sas_script()` of a run (`sas_script(sas_run(code))`) now writes a step
  with a macro call on its lines as R code, as the translation does. Such a
  step stays SAS text only when its macro code must run again: macro
  statements on its lines, a call that changes global macro variables, a
  macro WARNING or SYMBOLGEN lines. A step that a macro call generated, or
  that has one on its lines, carries the call in a comment above it
  (`# macro call, SAS line 12: %derive(in = dm)`).

## sasonr 0.1.1.9043

Internal changes only.

## sasonr 0.1.1.9042

Internal changes only.

## sasonr 0.1.1.9041

* Performance: in `PROC SQL`, a join that is computed once for the next
  join, `ORDER BY` or `GROUP BY` now keeps only the columns the query reads.
  A self-join of a wide data set with a filter on one side runs about
  twice as fast. The rows and their order do not change.

## sasonr 0.1.1.9040

* PROC SQL: a constant expression whose value is -0 (for example
  `PROBIT(0.5)`) keeps its sign in the result. It used to give 0.

* Log pages with ERRORs: under a finite PAGESIZE= a log with a step stopped
  by an ERROR, steps in syntax-check mode and PROC SQL in NOEXEC mode is now
  paged. Such logs used to stop with an error.
  * A PROC step stopped by an ERROR writes no blank line after its timing
    lines. The log shows two blank lines before the first line of the next
    step instead, also when that step comes in a later submission of the
    session.
  * A DATA step whose text does not parse counts as a step of its own.
  * The ERRORs and WARNINGs whose place in the log is known: a data set or
    variable that does not exist, the numbered syntax ERRORs 22, 76 and 200,
    the WARNINGs of a stopped step and an unresolved macro variable
    reference. Other messages still stop the paging with an error.
* `PROC PRINT`: the ERROR for a `VAR` or `BY` variable that does not exist
  ends with a period, "ERROR: Variable X not found."
* New option `sasonr.timing`: with `options(sasonr.timing = TRUE)` the
  result of `sas_run()` has `$timing`, the time of each step split into
  translating, reading library members, running the step, writing library
  members and the log. The option is off by default; then nothing is
  measured.

## sasonr 0.1.1.9039

* Performance: more DATA steps run vectorised instead of row by row.
  * A sum statement whose total is reset to a constant under a condition on
    the current row, such as `if level = 0 then ord = 0; else if
    first.soc then ord + 1;`. The reset must come before the sum statement.
  * A one-dimensional numeric `_TEMPORARY_` array with a constant initial
    value for each element that the step never assigns, such as
    `pct = count / bign{trtn} * 100;`. A subscript out of range still stops
    the step with an ERROR.
* Breaking: `sas_session_add()` is renamed `sas_work_add()`, which pairs
  with the getter `sas_work()`. The arguments and the behaviour are the
  same; the old name is gone.
* RStudio addins: before Submit SAS file or Submit SAS selection runs a
  program, a dialog lists the WORK data sets the program reads but WORK
  lacks. Each one gets a data frame of the global environment, a data set
  of a package or an R expression; Run adds them with `sas_work_add()`,
  prints that call and submits the program. The new addin Manage WORK data
  adds, replaces and removes WORK data sets the same way. In the session of
  the addins, "File WORK.X.DATA does not exist." is followed by a NOTE that
  shows the `sas_work_add()` call. The dialog needs the shiny and miniUI
  packages (see `?sasonr_work_dialog`).
* Log pages in a session: under a finite PAGESIZE= the line count of the
  log now runs on over the submissions of a session (`sas_run(session = )`,
  the IDE addins, the step verbs such as `sas_proc_step()`). A page header
  can fall anywhere in a later submission, as in one long program. Such
  programs used to stop with an error.
* Performance: writing a member of a permanent library to its `.sas7bdat`
  file trims the trailing blanks of each distinct character value once,
  and reading one pads each distinct value once. A clinical program that
  writes a large data set through `LIBNAME` runs about 2 seconds faster.
* Performance: in `PROC SQL`, a `WHERE` condition on one table of an inner
  join now also filters the table that is not read row by row, before the
  join. A join that is the operand of the next join is computed once. The
  rows and their order do not change.

* Error handling: a step that reads a data set that does not exist now
  stops with an ERROR, instead of failing as unsupported. The program goes
  on.
  * DATA step `SET` or `MERGE`: the step stops with 0 observations and the
    variables it compiled. The other data sets of the statement give their
    variables. A `WHERE` statement adds no variables. The `IN=` variable of
    the missing data set is not written. A name in `KEEP` or `DROP` that is
    not a variable writes "The variable x in the DROP, KEEP, or RENAME list
    has never been referenced." Syntax-check mode starts.
  * `PROC SORT`, `FREQ`, `MEANS`, `SUMMARY` and `REPORT` with a `DATA=` data
    set that does not exist: each variable of `TABLES`, `CLASS` and `VAR`
    writes "No data set open to look up variables." (`BY` of `PROC SORT`
    only in syntax-check mode). An output data set (`OUT=`, `OUTPUT OUT=`)
    is left with 0 variables and starts syntax-check mode, as `PROC SORT`
    always does. `PROC REPORT` and `PROC PRINT` do not start it.
  * `PROC SQL` reading a table that does not exist no longer starts
    syntax-check mode at `QUIT`. `SQLOBS` is 0 and `SQLRC` is 8. Under
    `NOEXEC` the ERROR follows the whole statement.
  * In syntax-check mode, `PROC FREQ` stopped by its one `TABLES` variable
    that is not on the data set leaves its `OUT=` data set with 0 variables.
  * `LIBNAME` with a folder that does not exist writes "Library X does not
    exist." and assigns the libref; `SYSLIBRC` is -70008. A member of such a
    library, or a member that is not in its folder, is a data set that does
    not exist: "File X.Y.DATA does not exist."
  * A macro variable that does not exist in the initial value list of an
    `ARRAY` statement writes ERROR 22, 200 and 76; the statement is ignored.
  * In syntax-check mode an ERROR follows the line of its statement (the
    last line of a `SET` statement). `PROC SQL` under `NOEXEC` checks the
    columns of a WORK table. `PROC TRANSPOSE` writes "Variable X not found."
    for its `ID` and `VAR` variables; `PROC REPORT` stops.
  * `PROC SORT` writes one ERROR per `BY` variable that is not found.
  * An open-code `%PUT` right after `RUN` or `QUIT` writes the WARNING for an
    unresolved reference before the echo of its line.

## sasonr 0.1.1.9038

* Faster handling of character values: trailing blanks are removed in one
  pass over each column, and the columns of SET and MERGE input are padded
  with one pass each. Results do not change.

* DATA step translation: more steps run vectorised instead of row by row.
  Data sets, NOTEs and listings do not change.
  * A step with several output data sets is vectorised. Without an OUTPUT
    statement every data set gets every row. `OUTPUT a;` writes the row to
    the named data sets only, `OUTPUT;` to all of them, in row order.
  * `stop;` or `if c then stop;` right after the SET statement is
    vectorised when `c` compares variables of the input data sets or `_N_`.
    The step reads the rows up to the row that stops and writes the rows
    before it.
  * A PUT statement followed by other statements is vectorised. Each PUT
    writes the values of the row as they are where it stands, and the log
    lines come in row order, the lines of one row in statement order. Steps
    with a sum statement or a retained variable still run row by row.

## sasonr 0.1.1.9037

* DATA step translation: the annotation of a step's statements and
  expressions (variable types and lengths, the order in which variables are
  first referenced, the variables read, type conversions) is now walked in
  compiled code (C++). NOTEs, errors and the generated code do not change.
  Translating a step of 200 statements takes about 335 ms instead of about
  460 ms; the 19 DATA steps of the ADLB example take about 810 ms instead of
  about 870 ms.

## sasonr 0.1.1.9036

* Log:
  * A NOTE, WARNING or ERROR line longer than `LINESIZE=` wraps at a blank.
    The continuation lines start under the text after the prefix (6
    columns for a NOTE, 9 for a WARNING, 7 for an ERROR). A line that goes
    on holds at most `LINESIZE - 1` columns; the last line may fill all
    `LINESIZE` columns.
  * In the source echo a blank line follows the NOTE of `CREATE TABLE ...
    AS` in PROC SQL.
  * Log pages under a finite `PAGESIZE=` now also cover PROC SQL steps
    (`SELECT`, `CREATE TABLE ... AS`), PROC FORMAT, WARNING messages and
    wrapped message lines. Other PROC SQL statements still stop the program
    when the log needs more than one page.
* PROC REPORT writes its table to ODS RTF (`ODS RTF FILE= ... ODS RTF
  CLOSE;`) in the default style: one heading row (SPLIT= pieces on lines of
  their own), the values with their leading and trailing blanks removed,
  summary rows of BREAK and RBREAK in italics, the LINE text of COMPUTE
  blocks as a row over all columns, and the lines of COMPUTE BEFORE _PAGE_
  as heading rows above the column headings. WIDTH=, FLOW, SPACING=,
  HEADLINE, HEADSKIP and the rules and blank lines of BREAK and RBREAK
  apply to the listing only. A column is as wide as its widest cell (a
  heading by its widest word); a LINE row widens the columns it spans
  evenly. Forms that are not covered yet stop with a message: BREAK with PAGE, COMPUTE AFTER _PAGE_, a LINE
  pointer other than `@1`, LEFT or RIGHT on DEFINE, NOHEADER, CENTER, more
  than one table in a document.

* PROC REPORT tables wider than the page in ODS RTF are narrowed to fit
  when one column is wider than its longest word (or than the other
  columns allow): that column gives up the excess width and its text wraps;
  the other columns keep theirs. Wide tables with several such columns, a
  LINE wider than the page or no column to narrow stop with a message, as
  do headings between expansion characters such as `==x==`.

* ODS RTF character widths were refined (bold parentheses and equals signs
  among them): a column of long headings or values could come out one twip
  too narrow.

* ODS RTF titles and footnotes: up to three TITLE lines and four FOOTNOTE
  lines (was two and one). The ODS RTF widths of the apostrophe, and of the
  parentheses and the equals sign in bold text, are known.

## sasonr 0.1.1.9035

* DATA step translation: the control-flow graph of a step, its data-flow
  facts and the part of the L1/L2/L3 level that depends on them are now
  computed in compiled code (C++). The levels, their reasons and the
  generated code do not change. Translating a step of 200 statements takes
  about 460 ms instead of about 565 ms; the 19 DATA steps of the ADLB example
  take about 850 ms instead of about 1 110 ms.

## sasonr 0.1.1.9034

* Start-up: the first `sas_run()` in a new R session no longer loads
  collapse (with Rcpp) for a program that needs nothing from it, such as a
  DATA step without statistics or a PROC SQL query. The first run of such a
  program is about 0.15 s faster. Results do not change.

* DATA step speed: when a data error (an invalid argument, a division by
  zero) stops the vectorised run of a step that reads one data set with SET
  and keeps no values across rows, only the rows with the error are run again
  row by row; the other rows keep their vectorised values. The log (the NOTEs, the
  PDV dumps, `_ERROR_`, the ERRORS= limit, the "Missing values" counts) and
  the data sets are those of the row-by-row run of the whole step. A step of
  100 000 rows with one bad row runs in about 2 s instead of about 24 s.
  Steps that write PUT lines, read `_N_`, drop rows (a subsetting IF,
  DELETE) or have errors on many rows still run row by row as a whole.

## sasonr 0.1.1.9033

* DATA step parsing is now mostly compiled code (C++). Assignments, sum
  statements, IF, DO, SELECT, OUTPUT, BY, KEEP, DROP, LENGTH and the other
  simple statements, with their expressions, are parsed and turned into the
  syntax tree in C++. Other statements still use the R parser. Parsing a step
  of 200 statements takes about 4 ms instead of about 110 ms. The syntax tree,
  the translation and the error messages do not change.

## sasonr 0.1.1.9032

* PROC REPORT:
  * DEFINE `FLOW` wraps a character value in its column: at the last blank
    that fits, at the SPLIT= character, or after WIDTH characters when a word
    is longer than the column. The other columns of the row print on its
    first line.
  * DEFINE `CENTER` centres the values and the heading of a column.
  * A character value wider than its column is cut at the column width
    instead of stopping the step.
  * `COMPUTE BEFORE` / `COMPUTE AFTER` blocks (the report, an ORDER or
    GROUP item, `_PAGE_`) with `LINE` statements: text, `@n` pointers from
    the first page column, `n*'text'`, an item or `item.statistic` with a
    format. A LINE without a pointer is centred over the report.
  * A report longer than a page is cut into pages: each page repeats the
    titles, the `COMPUTE BEFORE _PAGE_` lines and the headings, and shows the
    ORDER values again on its first row; `COMPUTE AFTER _PAGE_` lines sit at
    the bottom of the page. `BREAK ... / PAGE` starts a new page. The log
    NOTE gives the range of printed pages.
* `sas_settings()` has a `footnotes` argument (the session's FOOTNOTE
  lines in `sas_settings(session)`).

## sasonr 0.1.1.9031

* Log messages:
  * PROC FORMAT writes "NOTE: Format X has been output." (or "Informat X")
    after each VALUE, PICTURE or INVALUE statement.
  * A word followed by `=` in the SET statement that is not a SET option
    gives ERROR 22-322 (with the expecting list) and ERROR 76-322.
  * A missing right operand of `+` in an assignment (`x = 1 + ;`) gives
    ERROR 22-322 with the expecting list.
  * Under NOEXEC, PROC SQL still checks each statement: a table that does
    not exist, a constant of the other type in a VALUES clause and a
    character constant set into a numeric column by UPDATE give their
    ERRORs instead of "Statement not executed".
  * `<>` used as MAX in a DATA step writes
    'NOTE: The "<>" operator is interpreted as "MAX".' once per statement.

## sasonr 0.1.1.9030

* The lexer is now compiled code (C++, through the cpp11 headers). Reading the
  tokens of a program is 60 to 120 times faster: about 1 ms instead of 60 to
  130 ms for a step of 200 statements. `sas_lex()` gives the same tokens as
  before, with `lossless = TRUE` too; both come from the same lexer. sasonr
  now needs a C++ compiler to be installed from source (Rtools on Windows).

## sasonr 0.1.1.9029

* Translating a DATA step is faster again: a DATA step looks for library
  references outside its expressions only, the layout pass skips code that
  has nothing to rewrite, and a batch run no longer asks for the IDE's
  capabilities. A small step runs about 15 % faster, a step of 200 statements
  is translated about 12 % faster, a macro-heavy step about 20 % faster.

## sasonr 0.1.1.9028

* `FILE PRINT` in a DATA step writes the PUT lines to the listing. Each page
  holds the TITLE lines and then the lines that fit in PAGESIZE= (no blank
  line after the titles). The log gets "NOTE: <n> lines were written to file
  PRINT." before the step's other NOTEs and "NOTE: The DATA step printed
  page N." after them; a step that writes no line gets the first NOTE only.
  FILE PRINT options, CENTER, FOOTNOTE lines, lines longer than LINESIZE and
  blank lines at the edge of a page fail loud.
* A PROC SQL step without QUIT at the end of the program also writes its
  "printed page" NOTE in the script of the program: `sas_src()` gains
  `end = TRUE` for the last piece of a program.

## sasonr 0.1.1.9027

* PROC SQL moves less data between R and DuckDB. A CREATE TABLE or SELECT
  that reads one table and does not group takes the columns it copies
  unchanged from the R data set (only row numbers come back from DuckDB),
  a table PROC SQL created keeps its values without trailing blanks for the
  next statement and for the result, and a join computed once counts its
  rows without a second query. Copying a two-million-row table with a WHERE
  clause takes about a quarter of the time.

* Every procedure that writes listing output writes the NOTE "The PROCEDURE
  <name> printed page N." (or "printed pages N-M.") after its other NOTEs,
  with the page numbers of the session listing. PROC SQL and PROC DATASETS
  write it when the step ends (QUIT, or the next step). A procedure that
  writes nothing to the listing (NOPRINT, ODS LISTING closed) writes no such
  NOTE.
* IF / ELSE IF chains and SELECT groups in vectorised DATA steps are faster:
  each condition is evaluated only on the rows that no earlier branch took,
  and each value only on the rows of its branch. A condition inside an IF
  block is evaluated only on the block's rows.

* Conditions made of comparisons and logical operators no longer scan their
  0/1 values for numbers below the smallest normal number; such numbers in
  the operands are still found by the comparison itself.

## sasonr 0.1.1.9026

* Reading and translating a program is faster: the scanner and the macro
  processor move over runs of ordinary characters at once, a step's code is
  laid out once, and outside an interactive session no IDE is probed. A step
  of 200 statements is translated about 15 % faster, a macro-heavy step about
  25 % faster.

## sasonr 0.1.1.9025

* Procedure output carries the default title "The sasonr System" as TITLE1
  when no TITLE statement is in effect, in place of the default title of SAS.
  `TITLE;` removes it and `TITLE2` keeps it, as for any TITLE1. The option
  `sasonr.default_title` sets another default title (`""`: none);
  `sas_settings()` starts with the same title.

* Sorting and BY-group processing of character variables are faster: sort
  keys and trimmed values are computed once per distinct value, and a
  variable whose values have no trailing blanks is used as it is.

## sasonr 0.1.1.9024

* SET and MERGE write the WARNING "Multiple lengths were specified for the
  variable ... by input data set(s)" when a later data set has a longer
  length for a variable than the one the step took from an earlier data set.

* The WHERE line of the "There were N observations read" NOTE puts a NOT
  operand of AND or OR in parentheses, writes a chain of one operator
  without nesting, and moves a NOT of AND/OR inward
  (`not (a > 0 and b > 0)` is written `(a<=0) or (b<=0)`).

* PROC SQL writes the NOTE "The query as specified involves ordering by an
  item that doesn't appear in its SELECT clause."

* PROC REPORT writes the NOTE "The PROCEDURE REPORT printed page N." with the
  page number of the session listing.

* PROC REPORT: a heading line after the SPLIT= character drops one leading
  blank.

* Running a program in a session that already holds many WORK data sets is
  faster: each `sas_run()` now prepares the result only for the data sets the
  submission created or replaced, not for every WORK data set again.

* Match-merges (`MERGE` with `BY`) of data sets with many variables are
  faster: the rows each variable takes are worked out once for all variables
  that come from the same data sets.

* Under a finite `OPTIONS PAGESIZE=` (with NODATE NONUMBER) the log is now
  broken into pages like a batch log: each page holds PAGESIZE lines and
  starts with the page header line `The sasonr System` after a form feed,
  and a blank line. The lines of a batch log that
  sasonr's log does not show (the timing lines of each step, the NOTE about printed
  pages) count. `options(sasonr.log_start_lines =)` gives the lines of the
  first page before the program (default 0). Before, a log longer than one
  page stopped the program. A log whose lines are not all known (PROC SQL,
  PROC FORMAT, ERRORs, several steps on one line, ...) still stops the program
  when it may be longer than one page.

* PROC SQL joins with a WHERE condition on one table run faster. Such a
  condition now filters its table before the join where this keeps the order
  of the rows, and a join that ORDER BY or GROUP BY reads again is computed
  once per query. A self-join of a 60 000-row table filtered to one parameter
  went from about 9 s to about 2 s.

* PROC REPORT runs under `OPTIONS MISSING=`: the ordinary missing value of a
  numeric item prints as the MISSING= character (a blank for `MISSING=' '`),
  in the decimal point column of a `w.d` format.

* PROC REPORT: the `MISSING` option (on the PROC REPORT or DEFINE statement)
  now works with numeric ORDER and GROUP items. Rows whose value is `.`,
  `._` or `.A`-`.Z` are kept and ordered by ORDER=; without `MISSING` they
  are left out of the report.

## sasonr 0.1.1.9023

* PROC REPORT: column headings with more than one line (split at `SPLIT=` or
  broken at the column width) now print each line of each heading. Before,
  every heading line repeated one segment and the headings of other columns
  could be blank.

* PROC REPORT: a COLUMN item that names a data set variable and is also a
  statistic keyword (such as `N` or `MEAN`) now stops with an error unless a
  DEFINE statement gives it the usage DISPLAY or ANALYSIS. Such an item is the
  statistic, not the variable, and was printed as the variable.

## sasonr 0.1.1.9022

* A `RETAIN` initial value of a variable read by `MERGE` with `BY` no longer
  shows on rows of a BY group where its data set has no observation: every
  BY group starts with the variables read by `MERGE` missing.

* A DATA step that lists variables read by `MERGE` in a `RETAIN` statement
  without initial values, only to set the order of the variables, no longer
  runs row by row:

  ```sas
  data adlb;
    retain studyid usubjid paramcd aval;
    merge adlb6 adsl;
    by usubjid;
  run;
  ```

  Variables read by `MERGE` are retained anyway, so such a `RETAIN` changes
  only the order. A `RETAIN` with an initial value, or of a variable the step
  assigns, still runs row by row.

* PROC SQL: a correlated subquery whose SELECT item is computed, such as
  `where p.n in (select q.v*10 from b q where q.id = p.id)`, now runs. The
  check for values that would write a message (an overflow, a division by
  zero) runs for each row of the enclosing query, where its columns are
  visible. Such a check in a correlated subquery of a grouped or HAVING
  query is still not supported and stops with an error.

## sasonr 0.1.1.9021

* A DATA step that looks values up in a hash object loaded with `DATASET:`
  no longer runs row by row. The common look-up

  ```sas
  if 0 then set param_lookup;
  if _n_ = 1 then do;
    declare hash par(dataset: 'param_lookup');
    par.definekey('lbtestcd');
    par.definedata('paramcd', 'param');
    par.definedone();
  end;
  set lb;
  if par.find() ne 0 then call missing(paramcd, param);
  ```

  runs as one keyed match over all rows. This also covers
  `rc = h.find(); if rc ne 0 then call missing(...);`, `rc = h.check();`,
  and `rc = h.find();` when the data variables are not retained. Results and
  the log are unchanged.

* The NOTE about the observations a hash object read with `DATASET:` now
  comes before the step's other end-of-step NOTEs, such as "Missing values
  were generated": the data set is read when `DEFINEDONE` runs.

## sasonr 0.1.1.9020

* DATA steps that assign under `IF ... THEN`, `ELSE IF`, `SELECT` or
  `IF ... THEN DO` compute each value only on the rows where its branch runs.
  A guarded division or `SUBSTR`, as in
  `if base ne 0 then pchg = (aval - base) / base * 100;`, no longer makes the
  whole step run row by row; on a step of 20000 rows this takes the time from
  seconds to a fraction of a second. The log is unchanged.

* PROC SQL: a correlated subquery that compares columns of its enclosing
  query of both types, as in
  `not exists (select * from b where b.id = a.id and b.adt > a.adt)`, no
  longer stops with "comparison between character and numeric values".
  Comparing a character value with a numeric one with `=` writes the PROC SQL
  ERROR "Expression using equals (=) has components that are of different
  data types.".

* Hash objects accept `multidata: 'y'`: a key may hold several data items,
  kept in the order they were added (a `DATASET:` loads every observation).
  `FIND` makes the key's first item current; `FIND_NEXT` and `FIND_PREV`
  move through the key's items, as in
  `rc = h.find(); do while (rc = 0); ...; rc = h.find_next(); end;`.
  `HAS_NEXT` and `HAS_PREV` set their `RESULT:` variable, `REMOVEDUP`
  removes the current item, `ADD` appends an item, `REPLACE` gives every item
  of the key the new data, `REMOVE` removes the key with all its items and
  `NUM_ITEMS` counts the items. With `ordered: 'a'` or `'d'`, iterators and
  `OUTPUT` sort the keys and keep each key's items in the order they were
  added. `FIND_PREV`, `HAS_PREV` and `REMOVEDUP` after `REMOVE` of the
  current item's key, `ADD`, `REPLACE` or `REMOVEDUP` while an iterator is on
  an item, a hash iterator or `OUTPUT` without `ordered:`, and the other
  methods for several items (`DO_OVER`, `REPLACEDUP`, `RESET_DUP`, `SUMDUP`)
  stop with an error that says they are not supported.

## sasonr 0.1.1.9019

Internal changes only.

## sasonr 0.1.1.9018

* A hash object's `DATASET:` argument may now carry data set options, as in
  `declare hash h(dataset: 'ex(where=(exdose > 0) rename=(exstdtc=st))');`.
  `KEEP=`, `DROP=`, `RENAME=`, `WHERE=`, `FIRSTOBS=` and `OBS=` apply in the
  same order as on a `SET` statement, so `WHERE=` uses the new names. Other
  options, and options that name a variable that is not on the data set, stop
  with an error that says they are not supported.
* An `ARRAY` of character variables with different lengths now runs (as in
  `array c{*} a b c;` or `array c{*} _character_;`): an assignment to an
  element stores the value with that element's length, and an element used
  as a value has the length of the longest element. A `$ length` in the
  `ARRAY` statement applies only to the elements that have no length yet.
* `sas_src()` has the arguments `col` and `places`: the program columns of a
  step's text, so a script from `sas_script()` writes the NOTE places of
  `sas_run()` for a step that starts after other text on its line and on
  lines with macro variable references.
* `YRDIF()` with the `'ACT/ACT'` basis now runs for dates in different
  years: the days in 365-day years over 365 plus the days in 366-day years
  over 366.
* `FLOOR()`, `INT()` and `CEIL()` of `YRDIF(start, end, 'AGE')` (or of
  `YRDIF()` with the basis omitted) now run for any two dates: the age in
  completed years, as in `age = floor(yrdif(brthdt, rfstdt, 'AGE'))`. The
  fractional age itself is still not supported.
* Fixed: a statement on a line with macro references in an `IF` branch that
  no row runs (as in a date-conversion macro) no longer stops the step because
  of the line and column of a NOTE it never writes.
* New: a DATA step or PROC COPY writes members through the XPORT engine
  (`libname out xport "file.xpt";`) as version 5 transport files: names in
  upper case, character values longer than 200 and labels longer than 40
  truncated with their NOTEs, numbers outside the IBM floating-point range
  stored as its smallest or largest value. Each DATA step rewrites the file;
  PROC COPY writes all the members it copies. Names and format names longer
  than 8 and a few numbers near the top of the range stop with an error.
* Fixed: the largest number of a transport file is read as a number, not as
  an infinity, and date, datetime and time variables of a transport file keep
  their stored values.
* Members written to a `.sas7bdat` library may now hold non-ASCII names,
  labels and values (written in UTF-8, the session encoding).
* A NOTE place in open code on a line with macro variable references (outside
  any macro call) now gives the column of the token in the program line,
  whatever the length of the resolved values; places in text that a macro
  call or a macro variable's value generates still stop with an
  "unsupported" error.  This holds for every kind of NOTE place and for the
  lines of an open-code `%IF`-`%THEN`-`%DO` block.
* Fixed: a NOTE place in a step that starts after another step or
  procedure on the same line gives the column in the program line; it was
  counted from the start of the step.
* Fixed: an operation whose operands are constants is folded at compile
  time also when an operand is itself a constant operation, as in
  `5 + 1 / 0` or `-1e300 * 1e300`.  A constant operation that gives a missing
  value (a missing operand, division by 0, a result too large) writes its
  compile-time NOTE and is a missing value for the operation around it; the
  run-time "Missing values were generated" NOTE now also lists the operation
  around it (`a + 1 / 0`).
* Fixed: a constant operation whose result is too large is a missing value at
  compile time; it is no longer computed again when the step runs and listed
  in the "Mathematical operations could not be performed" NOTE.  Its NOTE
  now has the second line "The number is >1.80E+308 or <-1.80E+308.".
* Fixed: an operator (`+`, `-`, `*`, `/`, `**`) whose result is too large for
  a number when the step runs now writes "NOTE: A number has become too large
  at line ... column ...", per value, as `DIF()` already did.

## sasonr 0.1.1.9017

* Fixed: an iterative `DO` loop now applies a small tolerance when its index
  passes the stop value by a tiny floating-point amount (for example
  `do x = 0 to 1 by 0.1;`); values on the edge of the tolerance stop with an
  error.
* Fixed: `UPDATE` runs one iteration per transaction row, so an explicit
  `OUTPUT` writes a row each time and `FIRST.`/`LAST.` follow the iterations.
  Duplicate master BY values together with `OUTPUT` or `FIRST.`/`LAST.` stop
  with an error.
* Fixed: a `SET` numbered range with missing members (`set a1-a5;`) reports one
  ERROR per missing data set and keeps the variables of the existing ones.
* Fixed: `PUT _ALL_` lists `IN=` variables first, then `END=`, `NOBS=` and
  `POINT=` variables in the order written, then the data set variables.
* The log no longer prints a read NOTE for a data set in a `SET` list that was
  never read.

## sasonr 0.1.1.9016

* New: PROC REPORT listing output (first stage): `COLUMN`, `DEFINE` with
  `DISPLAY`, `ORDER`, `GROUP` and `ANALYSIS`, `BREAK` and `RBREAK`, and the
  common listing options. `COMPUTE`, `ACROSS`, `OUT=`, `BY` and ODS
  destinations other than LISTING stop with an error for now.

## sasonr 0.1.1.9015

* ODS RTF documents include a bookmark for each table, and a document without
  tables is written with the document prefix only.

## sasonr 0.1.1.9014

* ODS RTF writes TITLE and FOOTNOTE lines (in the page header and footer, or in
  the body with BODYTITLE), left/right title segments (`J=L`, `J=R`), centred
  titles, and page numbers through `ODS ESCAPECHAR` with `{thispage}` and
  `{lastpage}`. Other title forms still stop with an error.

## sasonr 0.1.1.9013

Internal changes only.

## sasonr 0.1.1.9012

* Internal: PROC TABULATE and PROC PRINT render their listing, HTML and RTF
  output from the render model, with one style table and one RTF column-width
  function; output is unchanged, and very wide RTF tables no longer overflow
  the width sum.

## sasonr 0.1.1.9011

* PROC RANK computes `NORMAL=BLOM`, `NORMAL=TUKEY` and `NORMAL=VW` scores; tied
  values get the mean of the scores of their ranks. The scores are not exact
  to the last bit, so they stop with an error unless `options(sasonr.strict = FALSE)`.
* Internal: a render model for tables and documents (groundwork for RTF titles,
  footnotes and PROC REPORT).

## sasonr 0.1.1.9010

* PROC SQL accepts `DISTINCT` in `MEDIAN`, `NMISS` and `SUMWGT`
  (`NMISS(DISTINCT x)` counts each kind of missing value once), the
  `NOREMERGE` option (also in `RESET`) with the system option `NOSQLREMERGE`,
  and `SORTSEQ=ASCII`. Other `SORTSEQ=` values stop with an error.

## sasonr 0.1.1.9009

* PROC SQL writes the "Invalid (or missing) arguments" note for row-wise SUM,
  MEAN, MIN and MAX with several arguments, and the documented error text for
  an unknown function.

## sasonr 0.1.1.9008

Internal changes only.

## sasonr 0.1.1.9007

* Date functions and formats are faster: INTNX and INTCK for day, month,
  quarter and year intervals, MDY, the DATE7., DATE9., YYMMDD10. and
  MMDDYY10. formats, and the date informats (several times faster on columns).

## sasonr 0.1.1.9006

* PUT and INPUT in DATA steps that run row by row are faster (about a third
  less time per row for programs dominated by these calls).

* Date functions and formats are faster on vectors of dates between 1582 and
  3999: `INTNX` and `INTCK` with the `DAY`, `MONTH`, `QTR` and `YEAR`
  intervals, `MDY`, the formats `DATE7.`, `DATE9.`, `YYMMDD10.` and
  `MMDDYY10.`, and the informats that read year, month and day digits
  (`YYMMDD`, `MMDDYY`, `DDMMYY`, `E8601DA` and related). sasonr now imports
  lubridate.

## sasonr 0.1.1.9005

* PROC COMPARE gains options and tables: `NOVALUES`, `BRIEFSUMMARY`,
  `LISTEQUALVAR`, `TRANSPOSE`, `OUTSTATS=`, `BY` with `OUT=`, several `ID`
  variables, data set options on `COMPARE=`, and `VAR`/`WITH` variables that
  only one data set has (warning, note or error as documented). Its listing
  sizes columns for long and negative values and for formatted values.

* PROC COMPARE is much faster on large data: it compares column by column and
  formats the value cells of all variables at once.

* PROC COMPARE with `MAXPRINT=` or the default print limits under `BY` fails
  loud, because how the limits count across `BY` groups is not documented.

* PROC MEANS and PROC SUMMARY compute all cells of a CLASS analysis at once:
  several times faster with many CLASS levels (for example 10 000 levels of
  100 000 rows in about a sixth of the time before).
* DATA steps that run row by row (DO loops calling functions such as ROUND,
  INPUT, MOD and SUBSTR) are about a fifth faster.

## sasonr 0.1.1.9004

* PROC COMPARE without `MAXPRINT=` printed every unequal value. It now stops
  with an error when a variable has more than 50 unequal values or the
  comparison more than 500 (the documented default limits), until the output
  at those limits is supported.

* PROC MEANS builds its tables faster (about a third less time for typical
  programs), and the macro processor scans code by segments.

* Printing a result of `sas_run()` lists under "Translation" how each step
  runs, for example `DATA step (line 3): L1 vectorised` or
  `DATA step (line 9): L3 row by row`, in place of the former "Levels:" line.

## sasonr 0.1.1.9003

* Errors for unsupported features raised by a function or format now name the
  line of the statement that called it ("(SAS line N)").
* Running a program that stops with an unsupported feature is faster.

## sasonr 0.1.1.9002

* `FINV()` returns a missing value with an "Invalid argument" note for
  probabilities from 0.999999 on, and stops with an error for arguments
  outside the range it supports (also with `sasonr.strict = FALSE`).

## sasonr 0.1.1.9001

* PROC SQL query results now appear in the HTML output: the results page,
  `sas_html()` and `ODS HTML FILE=`. Each query is its own table with the
  titles and footnotes in effect.
* PROC SQL accepts column modifiers before `AS` (`x format=8.2 as y`), and a
  long numeric column heading wraps onto two lines at the right place.
* The screenshots in the IDE article are sharper.

## sasonr 0.1.1.9000

Internal changes only.

# sasonr 0.1.1

This version replaces the PROC SQL engine, adds PROC RANK and makes many
functions, formats and DATA steps faster. It contains breaking changes; read
that section first.

## Breaking changes

* PROC SQL runs every query as DuckDB SQL written from the parsed statement.
  The relational code of PROC SQL in R is gone and there is no second path, so
  some queries that ran before now fail loud (see "PROC SQL" below).
* The option `sasonr.sql_duck` is removed. Setting it has no effect.
* PROC SQL queries without ORDER BY whose row order is not known fail loud in
  every mode, also with `options(sasonr.strict = FALSE)`. Add ORDER BY to give
  the rows a defined order.
* `sas_proc_sql()` is now the procedure form of PROC SQL and takes no session:
  `sas_proc_sql(sql, tables = list(adsl = adsl), options = sas_sql_options())`
  returns a procedure result like `sas_proc_means()`. In a session use
  `sas_proc_step(s, sas_proc_sql(sql))`; `sas_proc_sql(s, sql)` is removed.
* The PROC SQL and RESET options that were accepted without effect now fail
  loud: DOUBLE, FLOW, FEEDBACK, NOERRORSTOP, NOREMERGE, SORTMSG, NOWARNRECURS,
  LOOPS= and UNDO_POLICY=. The default settings stay accepted.
* A character `NA` given to a `sas_f_*()` function counts as the blank value
  `" "`: `sas_f_upcase(NA_character_)` is `" "` and `sas_f_length(NA_character_)`
  is 1. The value functions (`sas_concat()`, `sas_min_op()`) read it as `" "`
  instead of `""`. A numeric `NA` stays the numeric missing value.
* A logical `NA` is read by the type of the argument; where the two readings
  differ (`CATS`, `LAG`) the call fails loud.
* `sas_f_lag()` of character values starts with `" "` instead of `""`.
* PROC SQL `ORDER BY` and `GROUP BY` no longer keep the input order of rows
  with equal keys. Where such rows differ the query fails loud.
* PROC SQL `UNION`, `EXCEPT`, `INTERSECT`, `DISTINCT`, `GROUP BY` and equality
  joins compare rows by their exact values: `0.1 + 0.2` and `0.3` are no
  longer one row.

## New features

* New PROC RANK with `TIES=MEAN`, `LOW`, `HIGH` and `DENSE`, `DESCENDING`,
  `GROUPS=`, `FRACTION`, `PERCENT`, `NPLUS1` and `SAVAGE`, and the VAR, RANKS,
  BY, WHERE and LABEL statements. The R forms are `sas_proc_rank()` and
  `sas_rank_options()`. `NORMAL=` fails loud.
* Permanent libraries: `LIBNAME ref 'dir';` reads and writes `.sas7bdat`
  members (DATA steps, PROC output data sets, PROC SQL `CREATE TABLE`), and
  PROC COPY copies data sets between libraries. Writing needs haven 2.6.0.9000
  or later.
* `sas_sql_options()` gives the options of the PROC SQL statement (NOPRINT,
  NUMBER, OUTOBS=, INOBS=, ...) as arguments.
* The option `sasonr.precision` sets the numeric precision accepted for
  results. For now only the default `"E0"` (exact results) is accepted.
* The option `sasonr.duckdb_memory_limit` sets the memory limit of the DuckDB
  database used by PROC SQL, as a number of bytes or a size such as `"2GB"`.
  The default is the smaller of 4 GB and a quarter of the available memory.
* PROC SORT accepts NOEQUALS for data of at most 100 KB.
* The PROC SQL option `_METHOD` is accepted. It does not change the results.

## PROC SQL

* Queries are translated to DuckDB SQL: joins, WHERE, GROUP BY and HAVING,
  summary functions with remerging, SELECT DISTINCT, ORDER BY, set operators
  and subqueries (scalar, IN, EXISTS, ANY and ALL, correlated or not).
* Rows come in the order of the PROC SQL plan: equality joins, merge joins,
  nested loops and sorts, including the order of rows with equal keys.
* MEAN, STD, VAR, CSS, CV, STDERR, USS and MEDIAN are computed over the rows of
  each group in the order they are read.
* PUT, INPUT, PUTN, PUTC, INPUTN and INPUTC apply their formats over the whole
  column at once. More SAS functions have exact forms in DuckDB (ROUND, SCAN,
  COMPRESS, FIND, PROPCASE, COUNTW, TRANWRD, CAT and others).
* Character columns with missing values or UTF-8 text are supported; `NA` is
  the blank value.
* Long expressions and long SELECT lists produce SQL that grows linearly with
  their size.
* What has no DuckDB form fails loud with the SAS line:
  * MONOTONIC() in HAVING or in a query of more than one table;
  * a join whose right operand is a join;
  * the row order of an inner or comma join of three tables or more without an
    ORDER BY that decides it;
  * AVG(), MEAN() and the other moments in a correlated subquery;
  * PROBIT, YRDIF, INTCK, INTNX, EXIST, and CAT functions with numeric column
    arguments;
  * a value that would write a message on a row, such as division by zero;
  * a column whose length comes from the values of a subquery.

## Improvements

* PROC SQL resolves qualified column names as documented for table aliases and
  reports every ambiguous reference before any join is built.
* PROC SQL `EQT`, `GTT` and the other truncated comparisons work in join
  criteria and in WHERE.
* Moment statistics of groups with no defined row order are approximate: strict
  mode stops, and `options(sasonr.strict = FALSE)` computes them in row order.
* A DATA step stopped by an error keeps an output data set that existed before
  it, with a WARNING that it was not replaced.
* A program passed as LATIN1 text keeps the bytes 0x80 to 0x9F as U+0080 to
  U+009F.
* PROC PRINT and PROC SQL listings follow the documented heading and column
  layout in more cases; layouts that are not supported yet fail loud.
* PROC MEANS of a data set without observations writes the NOTE "No
  observations in data set".
* More arguments, informats and formats of functions follow the documentation
  at the edges (missing and extreme values, widths, date and time formats);
  where a value is not certain the call fails loud.

## Performance

* Many functions work on whole columns instead of row by row, among them GCD,
  LCM, REVERSE, RANK, BYTE, WHICHN, WHICHC, CHOOSEN, CHOOSEC, GEOMEAN, HARMEAN
  and CATX; ANY*, NOT*, COUNTC, FINDC and PROPCASE are faster on ASCII text.
* A function called on a long column with few distinct values computes each
  distinct combination of arguments once.
* ORDINAL, INTNX and INTCK are faster on long vectors.
* DATA steps with LAG or DIF under IF conditions, with a retained running
  total, or that reset carried values in an IF-THEN DO block run over whole
  columns.
* Row-by-row DATA steps with many observations are faster: constant
  expressions are computed once over the input columns, unused input variables
  are not copied, and hash objects keep a constant lookup time.
* Writing numbers with a fixed number of decimals is about 2.5 times faster.
* Parsing, analysis, translation and execution take time proportional to the
  size of the program: long DATA steps, many BY variables, arrays, long
  DATALINES, wide data sets, many macro calls and `%DO` loops. A 432-line step
  with about 400 OUTPUT statements went from minutes to seconds.
* Programs with many steps no longer copy or list all of WORK for each step.
* Each `sas_run()` starts a few milliseconds faster; sessions share one DuckDB
  database.
* Large data frames with character columns are read into a run and returned
  faster, and a data frame replaced by a step no longer stays in memory.

## Bug fixes

* `PRXPARSE()` numbers its pattern ids from 1 in each step and gives the same
  id for the same constant pattern.
* `LENGTHM()` of `REPEAT()`, `CATS()`, `CATX()`, `TRANWRD()` and `QUOTE()` is
  32767.
* `CHAR`, `COMPRESS`, `FIND`, `FINDC`, `FINDW`, `SCAN`, `WEEK`, `MEAN` and
  `SUBSTRN` give the documented results for edge arguments.
* Vectorised calls give, row by row, what one call per row gives: `NVALID`,
  `WEEK`, `CDF`, `PDF`, `QUANTILE`, `VERIFY` and the CAT functions.
* The `LAG` queue of a character argument starts with blanks of the argument's
  length.
* Very long expressions and deeply nested IF, DO and SELECT blocks no longer
  exhaust the R stack; too deep nesting fails loud.
* PROC SQL `MEDIAN()` averages the two middle values of an even count as
  documented; `MEDIAN()`, `NMISS()` and `SUMWGT()` with DISTINCT fail loud.
* PROC SQL `GROUP BY` of a name that is both a column and a SELECT alias
  groups by the column.
* Character values with a byte below the blank sort and compare as if the
  shorter value were padded with blanks.
* A row-by-row step whose output keeps no variable writes its observations.
* Formats and informats: WORDDATE, WORDDATX, PVALUE, E, NEGPAREN, DOLLAR, time
  and ISO 8601 formats, and the COMMA, DOLLAR, NLNUM, TRAILSGN and date-time
  informats follow their documented forms at the edges.
* `CAT`, `CATS`, `CATT` and `CATX` write each number in its own format.
* The "may be incomplete" WARNING of `sas_markers()` points to the first line
  of the step.

# sasonr 0.1.0

The first numbered version. sasonr is in early development and not on CRAN
yet. This section lists what version 0.1.0 provides.

## Running SAS programs

* The statements that start many batch programs now run as in a batch
  session:

  * `DM` statements change nothing.
  * `ODS LISTING CLOSE;` keeps procedure output out of the listing;
    `ODS _ALL_ CLOSE;` closes every destination (pending ODS OUTPUT requests
    included); a procedure with no destination open then writes
    "WARNING: No output destinations active." to the log.
  * `FOOTNOTE` and `FOOTNOTE1`-`FOOTNOTE10` put their lines at the bottom of
    each listing page.
  * `TITLE` and `FOOTNOTE` accept the ODS format options (`J=`, `H=`, `F=`,
    `C=`, `BOLD`, `ITALIC` ...). They do not change the listing; HTML and RTF
    output under them is not available yet.
  * `OPTIONS MLOGIC` (and `MLOGICNEST`) writes the macro trace lines to the
    log, `OPTIONS SYMBOLGEN` the values macro variable references resolve to.
  * `OPTIONS MINOPERATOR` and `MINDELIMITER=`, and the `%MACRO` options of
    the same names, turn on the macro `IN` and `#` operators.
  * `OPTIONS MISSING=` sets the character written for missing numeric values.
  * `ORIENTATION=`, the margin options, `MAUTOSOURCE`, `MRECALL`,
    `SASAUTOS=`, `NOQUOTELENMAX`, `MERGENOBY=NOWARN` and `BYLINE` are
    accepted. `MSGLEVEL=I` is not available yet (its INFO lines are not
    written).

* Breaking: quoted strings of a `TITLE` statement are joined without a blank
  (`title 'a' 'b';` is the title "ab").

* `VVALUE()` of a numeric variable keeps the blanks its format writes before
  the value.

* `sas_script()` writes a DATA step that reads one data set with SET, or
  several with MERGE and BY, as a function of the data it reads:

  ```r
  s |>
    sas_data_step(
      data = "b",
      set = "a",
      by = id,
      \(df) {
        df |>
          dplyr::mutate(y = sas_rt_arith(x, 1, "+", .at = c(6L, 29L))) |>
          sas_data_output("b", keep = c("id", "x", "y")) |>
          sas_step()
      },
      .sas_src = sas_src(6L, r"(data b; set a; by id; y = x + 1; run;)")
    )
  ```

  * The arguments declare what the step reads: `set` or `merge` (IN= as
    `sas_dataset(in_var = )`), `by`, `end`, and `dow = TRUE` for a
    DO UNTIL (LAST.x) loop around SET and BY.
  * The function gets the rows as the step reads them, with the FIRST.,
    LAST., IN= and END= variables.
  * LENGTH, FORMAT, INFORMAT, LABEL and ATTRIB statements become `attrs` of
    `sas_data_output()`.
  * `sas_run()` runs the same function, so a script and its run take one
    code path.
  * Other DATA steps keep the function of `work`; a comment above the call
    says why (for example a WHERE statement, PUT statements or a step that
    runs row by row).
  * The function reads the variables by the names the translation gives
    them (lower case). Once edited, it runs as a function written by hand,
    which gets the variables by their display names and runs as written:
    its SAS text gives the source lines of the log, its messages have no
    line and column, and a data error is a NOTE and an R warning.

* New: the SAS operators and value rules as R functions, for your own R
  code (reference section "SAS operators and values"). Translated code calls
  the same functions, so a translated script uses the names of the SAS operators:
  * comparisons `sas_eq()`, `sas_ne()`, `sas_lt()`, `sas_le()`, `sas_gt()`,
    `sas_ge()` (`colon = TRUE` for `=:` and the other colon modifiers),
    `sas_in()` (`colon = TRUE` for `IN:`) and `sas_between()`;
  * logic `sas_and()`, `sas_or()`, `sas_not()` and the truth value
    `sas_true()`;
  * arithmetic `sas_add()`, `sas_sub()`, `sas_mul()`, `sas_div()`,
    `sas_pow()`, `sas_neg()`;
  * `sas_concat()` (`||`), `sas_max_op()` (`<>`), `sas_min_op()` (`><`);
  * `sas_by_first()` and `sas_by_last()` (FIRST. and LAST.),
    `sas_f_lag()` and `sas_f_dif()` (LAG and DIF over a whole vector),
    `sas_as_char()` (the value of a character variable of a given length).

  They follow the documented SAS rules: a missing value is smaller than every number,
  trailing blanks do not count in comparisons, a special missing value gives
  `.` in arithmetic, and a comparison or a logical operator gives 1 or 0.
  Division by 0, overflow and invalid powers give a missing value and a
  warning of class `sasonr_data_error` with the text of the NOTE (inside a DATA step
  function, a NOTE in the log):

  ```r
  sas_eq("AB  ", "AB")
  #> [1] 1
  sas_lt(NA, -1e300)
  #> [1] 1
  sas_eq(c("ABC", "AXC"), "AB", colon = TRUE)
  #> [1] 1 0
  dplyr::filter(df, sas_true(sas_eq(x, "AB")))
  sas_div(1, 0)
  #> [1] NA
  #> Warning: NOTE: Division by zero detected.
  ```

  `sas_eq()` now returns 1 or 0, the value of a SAS comparison, instead of
  `TRUE` or `FALSE`; wrap it in `sas_true()` inside `filter()`. Do not
  subset with the 1/0 result: `df[sas_eq(df$x, "A"), ]` takes row 1 for
  every match instead of the matching rows; write
  `df[sas_true(sas_eq(df$x, "A")), ]`. A character `NA` counts as the blank
  value in all these functions. `sas_cumsum()` gives the running total of
  the sum statement of translated code (`collapse::fcumsum()`, one row after
  the other in double precision). Scripts
  written by an earlier version keep working: the run-time helpers they call
  (`sas_rt_eq()`, `sas_rt_char()` ...) forward to the new functions.

* DATA steps that run row by row are faster, with the same results and log:
  * the program data vector is an environment, so a statement changes one
    variable without copying the others;
  * SET, MERGE and UPDATE read an observation from the columns of their
    input, and OUTPUT writes into column buffers that become the output
    data set once, at the end of the step;
  * DELETE, RETURN and the subsetting IF end an iteration as plain control
    flow;
  * the loop of the step is compiled to byte code once.
  The code that `sas_script(tidy = FALSE)` shows for such a step calls
  `sas_rt_step_loop()`, `sas_rt_iter_begin()` and `sas_rt_iter_end()`; the
  base package compiler is a new dependency. A script that an earlier
  version of `sas_script()` wrote for such a step stops with a message that
  asks to write it again with `sas_script()`.

* More DATA steps run as vectorised code instead of a loop over the rows,
  with the same results:
  * a sum statement inside IF or SELECT whose condition reads only the
    current row (`if y > 1 then total + x;`), and a sum reset to a missing
    value at the start of each BY group;
  * the DOW loop (`do until (last.g); set have; by g; ... end;`) with
    `v = sum(v, x)` accumulations, sum statements and assignments;
  * OUTPUT statements anywhere outside DO loops: `if c then output;` keeps
    the rows where `c` is true, and several OUTPUT statements each write the
    columns as they are where the statement stands;
  * iterative DO loops with constant bounds and at most 100 iterations
    (`do i = 1 to dim(a);`, `do v = 0, 1;`), unrolled, also when they
    reference array elements.
  Running sums use `collapse::fcumsum()`, which adds in row order in double
  precision as the sum statement does; collapse is a new dependency. In
  `sas_script(tidy = TRUE)` a step with a sum statement now runs in a session
  block.

* A sum statement whose variable has `RETAIN v .;` keeps the total missing
  until the first value that is not missing; vectorised code started it at
  0.

* DIF of a special missing value (`.A`) is the ordinary missing value `.`,
  in vectorised and in row-by-row steps (vectorised steps kept `.A`). A
  difference too large for a number gives a missing value and the data
  error "A number has become too large" with its place, instead of an
  infinite value.

* MERGE with BY matches the observations of all BY groups at once instead of
  one group at a time: a merge of two data sets of 100,000 observations each
  takes seconds instead of several minutes, with the same result.

* MERGE with BY of data sets that all have no observations no longer stops
  with an R error: the step writes a data set without observations that has
  the variables of all of them.

* New `sas_log_tab(session)`: the log of every submission to a session, in
  order, in a `.log` file opened in an editor tab of the IDE with the cursor
  on its last line (the text the console prints, without colours).
  `options(sasonr.log_tab = TRUE)` opens it after each submission; it is off
  by default. The file is deleted when the session is closed.

* Two RStudio addins, "Submit SAS file" and "Submit SAS selection", submit
  the document in the source editor, or the selected code (the line of the
  cursor when nothing is selected), to the session kept in the global
  variable `sasonr_session` (made by the first submission) and print the
  result. In Positron and VS Code the command "R: Launch RStudio Addin"
  lists them (`?sasonr_addins`).

* New `sas_run_job(file)`: a long program runs in another R process and its
  result is saved to an RDS file. In RStudio it is a background job with a
  line per step in the Background Jobs pane; elsewhere it is a background
  process of the callr package (now in Suggests), with the log in a text
  file. The process takes the library paths, `sasonr.*` options and
  `SASONR_*` variables of the console; the job files are kept in the user
  cache directory of sasonr.

* New `sas_view(x, member)`: a data set in the data viewer of the IDE, each
  value written with the format of its variable (as `PUT()` writes it) and
  the variable labels as column labels. The viewer gets a copy; the data
  set is not changed. It takes a session and a member (`"trial"`,
  `"libref.member"`), a program or procedure result, or a data frame. Outside
  an interactive session it returns the copy without opening the viewer.
  It writes the first 1000 observations (`n`, `options(sasonr.view_rows)`).
  The preview of the Connections pane shows the same formatted values.

* Special missing values (`.A`-`.Z`, `._`) of `.sas7bdat` members of
  SASHELP are now read as special missing values, as they already were
  from transport files.

* New `sas_connect(session)` and `sas_disconnect(session)`: the session in
  the RStudio Connections pane, with its libraries (WORK, SASHELP when a
  SASHELP directory is set, and the LIBNAME librefs), their data sets and
  the variables of each data set with type and length (`Char 8`, `Num 8`),
  format and label; a preview shows the first rows. In RStudio each new
  session appears there by itself and the pane is refreshed after each
  submission. `options(sasonr.connections = FALSE)` turns that off.

* New `sas_markers(x)`: the ERROR and WARNING messages of a result or a
  session as a table of program file, line, column, type and message. In
  RStudio they are shown in the Markers pane after each submission; in
  Positron, VS Code and terminals with links, the ERROR and WARNING lines of
  a printed result link to the program line. A program given as a string
  gets a temporary copy that the markers and links open.
  `options(sasonr.markers = FALSE)` and `options(sasonr.hyperlinks = FALSE)`
  turn them off.

* Breaking: PROC FORMAT has the two forms of the other procedures.
  `sas_proc_format(value = ..., invalue = ..., picture = ...)` takes no
  session and returns a format catalog (class `sasonr_format_catalog`):
  printing it lists the formats with their type and number of ranges, and
  catalogs combine with `c()`. A procedure on a data frame uses the formats
  through `.settings = sas_settings(formats = catalog)`. The session
  argument moved to the step form: `s |> sas_proc_step(sas_proc_format(...))`
  replaces `s |> sas_proc_format(...)`, and `sas_script()` writes that call.
  The options of the PROC statement are `options = sas_format_options()`.
  Each statement is one string (`value = !!txt` for a text in a variable);
  a macro reference in it stops with an "unsupported" error, as the
  procedure form has no macro processor.
  The format options MIN=, MAX=, FUZZ=, JUST, UPCASE and NOTSORTED of a
  VALUE or INVALUE statement now stop with an "unsupported" error in
  programs too; before they were accepted, and all of them but UPCASE were
  ignored.

* New `sas_format_factor(x, fmt, order, proc, missing)`: the values written
  with a format, as a factor whose levels come in the order PROC FREQ, PROC
  MEANS, PROC SUMMARY or PROC TABULATE lists the class levels under the
  `ORDER=` option (`"internal"`, `"formatted"`, `"data"`, `"freq"`) and the
  MISSING option. Level orders that are not established stop with an
  "unsupported" error:
  * `ORDER=FORMATTED` for PROC FREQ;
  * `ORDER=FORMATTED` on numbers whose formatted texts differ in length, for
    PROC MEANS and SUMMARY, and for PROC TABULATE with a built-in format
    other than `BEST12.`;
  * missing levels of PROC MEANS and SUMMARY;
  * for PROC FREQ: a format that writes a missing and a nonmissing value
    with the same text; character values that differ only in their leading
    blanks; `ORDER=FREQ` ties of numbers whose texts differ in length or do
    not sort as their values; `ORDER=DATA` with MISSING when there are
    missing values;
  * for PROC MEANS, SUMMARY and TABULATE: two levels with the same text.
    PROC FREQ groups by the formatted value, so there such values form one
    level.

* New `sas_format_labelled(x, fmt)`: a discrete user VALUE format (single
  values, numeric or character) as haven value labels. Ranges, `OTHER`,
  nested formats, PICTURE formats, labels for missing values and special
  missing values in `x` stop with an "unsupported" error.

* New `sas_results(s)`: the results page of a session, one HTML page with
  the procedure output of every submission and a contents panel of steps and
  tables. In an interactive session with a viewer it opens by itself and is
  refreshed after each submission with output; `options(sasonr.results_page =
  FALSE)` turns that off. New article "IDE integration".

* Breaking: `sas_tables()` of a procedure result now gives the tables as the
  data sets of the ODS OUTPUT statement: one tibble per table name, with the
  tables of one name merged and the BY variables in front. `sas_tables(x,
  match_all = TRUE)` gives one data set per table, named `Summary`,
  `Summary1`, ..., with its ODS path and BY values as attributes.
  `as_tibble()` and `tidy()` give the first of them. The data sets are
  available for the PROC MEANS Summary and PROC TABULATE Table tables.
  `sas_tables()`, `as_tibble()` and `tidy()` of PROC FREQ, PROC UNIVARIATE
  and PROC COMPARE results now stop with an "unsupported" error, as do PROC
  TABULATE with BY groups and PROC MEANS with MAXDEC= or STACKODSOUTPUT;
  use the listing, `sas_html()` or `res$tables` (the tables as the listing
  shows them). `ODS OUTPUT Summary=` with STACKODSOUTPUT and PROC TABULATE
  OUT= or `ODS OUTPUT Table=` with BY groups now stop with an "unsupported"
  error in programs too.

* New help page `?sasonr_ide` with the options for the IDE features that
  are coming: a results page in the Viewer, a log tab, the Markers pane, the
  Connections pane, background jobs and links in the log. Each feature has
  an option and an environment variable (`TRUE`, `FALSE`, or `NULL` for
  "where the IDE offers it"); `options(sasonr.ide = FALSE)` turns them all
  off. Nothing changes yet in what sasonr shows.

* PROC PRINT has the two forms of the other procedures.
  `sas_proc_print(df, ...)` is the procedure on a data frame, with the
  options of the PROC statement as `options = sas_print_options(noobs = TRUE,
  split = "*")` (NOOBS, LABEL, SPLIT=, OBS=, N, UNIFORM, CONTENTS=; or a
  plain list) and the statements `var`, `id`, `by`, `sum`, `sumby`, `where`
  and `format` as arguments. `sas_proc_step(s, sas_proc_print(data =
  "vitals", ...))` runs the step in a session and is what scripts now write
  for PROC PRINT steps; the session verb `sas_proc_print(s, ...)` is removed.
  WIDTH= now stops with an "unsupported" error (the column widths it asks
  for are not implemented; before, it was ignored).

* PROC PRINT has an HTML view: one table per BY group under its BY line, the
  Obs or ID column as row headings, numbers on the right and character values
  on the left, SPLIT= headings on several lines, the SUM totals in the heading
  style and the N line across the table. A numeric ID variable and a variable
  name that the listing writes on several lines stop with an "unsupported"
  error in the HTML document.

* PROC PRINT lines up the decimals of an unformatted number within each BY
  group: with SUM, over the values of the group, its subtotal and, in the last
  group, the grand total (before, across all groups). A BY group of one
  observation has no subtotal line.

* `sas_tables()`, `as_tibble()` and `tidy()` of a PROC PRINT result stop with
  an "unsupported" error: PROC PRINT has no output tables. `sas_listing()` and
  `sas_html()` show the printed table.

* A character value that starts with a minus sign, other than a minus sign
  followed by digits or by letters, stops the HTML view of PROC PRINT with an
  "unsupported" error, as does an ID value that starts with a minus sign.

* The HTML document aligns its cells as the HTMLBlue style of the HTML
  destination does: in PROC FREQ the headers of number columns and the column
  levels of a crosstabulation are on the right, the crosstabulation legend
  stands beside its table, and footers (the chi-square warning, the risk
  difference and binomial notes) are centred below the table; PROC MEANS
  writes its CLASS levels and variable names as row headings in the data
  style; PROC TABULATE puts its values at the bottom of their cells and its
  column headings in the centre. Headers have the light blue background of
  that style, the grid lines are single and the procedure title is upright.

* `sas_listing()` takes a `sas_run()` result too, and `res$html` gives the
  HTML document of a result (built when it is asked for, as `sas_html(res)`).

* Printing a result shows everything at once (`?sasonr_print`). A result of
  `sas_run()` and a procedure result such as `sas_proc_means()` print the log,
  the listing and the data sets the step wrote (WORK data sets, or the OUTPUT
  data sets of a procedure), and show the HTML document in the viewer when R
  runs interactively with one. `options(sasonr.print = )` takes the new value
  `"all"` (the default); `"html"`, `"listing"` and `"both"` keep their
  meaning and now apply to `sas_run()` results too. Output without an HTML
  view prints a one-line note under the listing instead of failing. The
  headings are written to standard output with the rest of the printed
  result. In knitr documents a procedure result still shows its HTML document.

* A DATA step that an execution-time ERROR stops (for example SYMGET with a
  blank name) now sets SYSERR and SYSCC to 1012 and starts syntax-check mode
  (OBS=0) for the steps that follow, as documented for batch runs; with
  `on_error = "abort"` such a stop, and a step exception, end the run with an
  error. Under NONOTES the "stopped" and "OBS=0" NOTEs are left out.

* PROC FREQ statistics tables (ChiSq, OneWayChiSq, CMH, CommonRelRisks,
  BreslowDayTest, FishersExact, the binomial, relative risk and risk
  difference tables, and CrossTabFreqs with EXPECTED, DEVIATION or CELLCHI2)
  are not yet supported at full precision (their last bits): under strict mode
  `sas_tables()`,
  `as_tibble()` and `tidy()` of a PROC FREQ result stop with a
  `sasonr_strict_error` naming the table; `options(sasonr.strict = FALSE)`
  lets them through with a warning. The listing and `sas_html()` show them at
  their printed precision as before. The ChiSq table now holds each
  statistic at full precision (it kept 15 significant digits), and the cell
  statistics a crosstabulation does not request are missing in its table.

* PROC FREQ options PAGE and COMPRESS stop with an "unsupported" error when the
  step prints tables (their page layout is not implemented); with NOPRINT they
  are accepted as before.

* One path from SAS to R: `sas_run()` runs the R calls that `sas_script()`
  prints. A PROC step becomes one call of its verb, `sas_proc_<name>()`
  (SORT, DATASETS,
  APPEND, DELETE, FORMAT; MEANS, SUMMARY, UNIVARIATE, FREQ, TABULATE, COMPARE, CONTENTS, TRANSPOSE and PRINT: `sas_proc_step()`, below), with R arguments: data set
  names as strings, switches as `TRUE`, statements as arguments in the order
  of the step (`by = c(subj, desc(age))`). Data set options are built with
  `sas_dataset()`, WHERE with `sas_expr()`, variable lists with `sas_vars()`,
  the OUTPUT statement of PROC MEANS with `sas_stats_output()`, a TABLE with
  `sas_tabulate_table()`, FREQ TABLES and EXACT with `sas_freq_tables()` and
  `sas_freq_exact()`. Before a step runs, its call is converted back and
  must give the same step; a step it cannot hold runs from its source
  (`sas_proc()`).
* Every step verb takes `.sas_src = sas_src(lines, text)`, the program lines
  and text of the step, for the source echo and line numbers of the log;
  `sas_data_step()` requires it. `sas_proc()`, `sas_global()` and
  `sas_deferred()` take only `.sas_src`; `sas_options()`, `sas_title()` and
  `sas_proc_sql()` take it in place of `line`.
* `sas_step_error()`: in a script, a step that stops with an ERROR (its
  text does not parse or does not compile) runs again from its source. It
  checks that the step stops and which data sets it leaves in WORK. The steps
  after it are checked in syntax-check mode, which carries over from verb to
  verb (the printed script marks such a DATA step); a `sas_run()` on the
  session starts outside it. `sas_proc_sql()` runs its statements one at a
  time. A stopped step in macro-generated text fails loud in `sas_script()`.
* The text form of the first verbs (`sas_proc_sort(s, "data=a out=b", by =
  "x", line = 8L)`), a WHERE condition and data set options in a plain
  string are errors: a plain string is a name or a value.
* Procedures on data frames take the arguments of the verbs:
  `sas_sort_df()`.
* PROC MEANS and PROC SUMMARY have two forms. `sas_proc_means(df, ...)` and
  `sas_proc_summary()` are the procedure: a data frame in (labels, formats
  and lengths read from its column attributes), a result object out, with
  the ODS tables (`as_tibble()`, `tidy()`, `sas_tables()`), the OUTPUT data
  sets with their attributes (`sas_out()`), the listing (`sas_listing()`),
  the messages (`sas_log()`), the HTML document (`sas_html()`), one row of
  facts about the step (`glance()`) and the call (`res$call`). The options
  of the PROC statement are one argument, `options = sas_means_options(nway
  = TRUE, maxdec = 2)` or a plain list; `data` and `stats` stay arguments.
  The settings the procedure reads (LINESIZE, user formats, titles) are
  `.settings = sas_settings(...)`; `sas_settings()` is exported, and
  `sas_settings(titles = ...)` puts TITLE lines at the head of the listing. A result prints when it is printed, never
  when it is made (see `?sasonr_print` for what it shows).
  `sas_proc_step(s, sas_proc_means(data = "adlb", ...))` runs the same call
  as a step in a session and is what scripts now write for these steps; the
  session verbs `sas_proc_means(s, ...)` and `sas_proc_summary(s, ...)` and
  the functions `sas_means_df()` and `sas_summary_df()` are removed.
* PROC UNIVARIATE has the same two forms: `sas_proc_univariate(df, ...)`
  on a data frame, with `options = sas_univariate_options(noprint = TRUE,
  pctldef = 4, vardef = "wdf")` or a plain list, and
  `sas_proc_step(s, sas_proc_univariate(data = "vitals", ...))` in a
  session, which scripts now write for these steps. The TITLE lines of the
  settings head the output of each analysis variable. The session verb
  `sas_proc_univariate(s, ...)` and `sas_univariate_df()` are removed.
* PROC FREQ has the same two forms. `sas_proc_freq(df, ...)` is the
  procedure on a data frame, with the options of the PROC statement as
  `options = sas_freq_options(order = "freq", nlevels = TRUE)` (or a plain
  list) and the statements as arguments (`tables = sas_freq_tables(...)`,
  `exact = sas_freq_exact(...)`, `by`, `where`, `weight`, `output`, `format`,
  `label`, `attrib`); it returns the result object, whose `sas_out()` gives
  the OUT= data sets. PROC FREQ output that is in the listing but not yet an
  ODS table (the exact chi-square tests, for example) makes `as_tibble()`,
  `sas_tables()` and `sas_html()` of the result stop with an error rather
  than leave it out; printing shows the listing. `sas_proc_step(s,
  sas_proc_freq(data = "ae", ...))` runs the step in a session and is what
  scripts now write for PROC FREQ steps; the session verb
  `sas_proc_freq(s, ...)` and the function `sas_freq_df()` are removed. The
  TITLE lines of a PROC FREQ listing come from the settings, as for PROC
  MEANS.
* PROC COMPARE has the same two forms. `sas_proc_compare(base, compare =
  comp, ...)` compares two data frames (named after the variables they are
  given as), with `out` and `outstats` as arguments, the options of the PROC
  statement as `options = sas_compare_options(method = "absolute",
  criterion = 0.01, outnoequal = TRUE)` (or a plain list) and the statements
  `id`, `by`, `var` and `with` as arguments; the result holds the report
  (`sas_listing()`), the OUT= and OUTSTATS= data sets (`sas_out()`) and the
  SYSINFO return code (`res$macro$sysinfo$value`). `sas_proc_step(s,
  sas_proc_compare(base = "a", compare = "b", ...))` runs the step in a
  session and is what scripts now write for PROC COMPARE steps; the session
  verb `sas_proc_compare(s, ...)` and the function `sas_compare_df()` are
  removed. The TITLE lines come from the settings. A COMPARE= data set
  sorted by PROC SORT can be compared in a step. The ODS tables of PROC
  COMPARE have no HTML view: `sas_html()` and ODS HTML stop with an
  "unsupported" error instead of drawing empty tables, and a result prints
  its listing.
* PROC TABULATE has the same two forms. `sas_proc_tabulate(df, ...)` is the
  procedure on a data frame, with `classdata` (a data frame) and `out` (the
  name of the OUT= data set) as arguments, the options of the PROC statement
  as `options = sas_tabulate_options(missing = TRUE, order = "freq", format =
  "8.2")` (or a plain list; FORMAT= is an option there and no longer clashes
  with the FORMAT statement, `format_opt` is gone), and the statements as
  arguments (`class`, `var`, `table = sas_tabulate_table(...)`, `keylabel`,
  `by`, `where`, `format`, `label`). `sas_proc_step(s, sas_proc_tabulate(data
  = "trial", ...))` runs the step in a session and is what scripts now write
  for PROC TABULATE steps; the session verb `sas_proc_tabulate(s, ...)`, the
  function `sas_tabulate_df()` and the run-time helper `sas_rt_tab_titles()`
  are removed. The TITLE lines come from the settings, above the output and
  above each BY group (with `#BYVAL`); titles above an output or a BY group of
  more than one page still stop with an "unsupported" error.
* PROC CONTENTS has the same two forms. `sas_proc_contents(df, out =
  "meta", options = sas_contents_options(varnum = TRUE))` describes a data
  frame as the data set `WORK.<name>`: its columns are the variables, with
  the type, length, format, informat and label of their column attributes,
  and the `label` attribute of the data frame is the data set label. The
  result holds the listing (`sas_listing()`) and the OUT= data set
  (`sas_out()`); it has no ODS tables. `sas_proc_step(s,
  sas_proc_contents(data = "adsl", ...))` runs the step in a session, with
  the sort information the session holds, and is what scripts now write for
  PROC CONTENTS steps; the session verb `sas_proc_contents(s, ...)`, the
  function `sas_contents_df()` and the run-time helper `sas_rt_contents()`
  are removed. The TITLE lines come from the settings, also for the
  CONTENTS statement of PROC DATASETS.

* PROC TRANSPOSE has the same two forms. `sas_proc_transpose(df, out =
  "wide", ...)` is the procedure on a data frame, with the options of the
  PROC statement as `options = sas_transpose_options(prefix = "v_", let =
  TRUE)` (or a plain list; LABEL= is an option there and no longer clashes
  with the LABEL statement, `label_opt` is gone) and the statements `var`,
  `id`, `idlabel`, `copy`, `by`, `where`, `format`, `label` and `attrib` as
  arguments. PROC TRANSPOSE prints nothing: `sas_out()` of the result gives
  the OUT= data set, and `sas_log()` the WARNING of a duplicate ID value
  under LET. `sas_proc_step(s, sas_proc_transpose(data = "labs", ...))` runs
  the step in a session and is what scripts now write for PROC TRANSPOSE
  steps; the session verb `sas_proc_transpose(s, ...)`, the function
  `sas_transpose_df()` and the run-time helper `sas_rt_transpose()` are
  removed. PROC SORT and PROC TRANSPOSE have their own articles.
* A further input data set of a procedure (PROC TABULATE `CLASSDATA=`, PROC
  COMPARE `COMPARE=`) is read on its own, after the main input, with one
  read NOTE: the WHERE statement and the data set options of the main input
  do not apply to it, also when it names the same data set. PROC TABULATE
  `CLASSDATA=` may name the `DATA=` data set again (in a program, in a step
  of a session and on data frames). In a step of a session, a further input
  that names the main input when data set options of the main input change
  its variables (`keep`, `drop`, `rename`) stops with an "unsupported"
  error.
* Run-time helpers that translated code calls are named `sas_rt_*`.
* R data frames given as WORK members (`sas_session(work =)`,
  `sas_session_add()`, `sas_run(work =)`, the `sas_*_df()` functions) have
  their column types checked. Factor and logical columns, which were
  silently treated as numbers, now fail loud (convert a factor with
  `as.character()`); integer columns become doubles; Date, POSIXct (time zone
  UTC) and hms columns are converted to SAS date, datetime and time values
  when every value converts exactly, with the format `DATE9.`, `DATETIME19.`
  or `TIME8.` unless the column carries one; `haven_labelled` columns give
  their values (tagged `NA` as special missing values). Column names must be
  valid SAS names, and two names that differ only by case fail loud.
* R data frames given as WORK members bring their column attributes: a
  `label`, a format and informat as haven writes them (`haven::read_sas()`
  gives them), the data set label. A format of a CLASS variable now groups
  its values in `sas_proc_means()` and the `sas_*_df()` functions as a
  FORMAT statement would; before, column attributes were ignored. A column
  whose attributes R copied from another column still in the data frame
  (`mutate(y = x * 2)`) loses them; the only column carrying the attributes
  of a column that is gone is taken as a rename (with a message); two or more
  such columns fail loud. WORK columns are stored without attributes. A
  plain `format` attribute (as fmtr writes: an sprintf string, a function or
  an `fmt` object) is not a SAS format: it is ignored, with a message naming
  the columns, and the column's `label` is read as usual.
* `sas_session_add(attrs = )`: replacing a data set with a data frame whose
  columns carry no attributes, where the old variables had a format, informat,
  label or a length other than the default, fails loud by default; `attrs =
  "keep"` keeps the old attributes, `attrs = "columns"` takes the columns as
  they are.
* `sas_work()` and the `work` element of `sas_run()` results give column
  names in the case the program or the input data frame wrote them (`Age`,
  `USUBJID`, `_TYPE_`, `COL1`); before, they were lower case.
* PROC MEANS and SUMMARY order CLASS levels with one stable sort (the same
  levels, faster on many groups).
* PROC DATASETS RUN groups: after RUN the procedure stays active until QUIT
  or the next step, and each RUN group runs when its RUN is read, with the
  options of the PROC DATASETS statement. Macro statements and global
  statements between groups see the state after the earlier group. In a
  script each group is one `sas_proc_datasets()` call whose `.sas_src` is the
  text of the group. A group that the next step or the end of the program
  ends, a group after one that stopped with an ERROR, KILL with more than one
  group, and groups in syntax-check mode fail loud.
* The log of PROC DATASETS: a blank line before what each RUN group writes
  and where the procedure ends after a RUN group; a MODIFY statement with
  more text on its line splits the echo of that line. DELETE of a member that
  does not exist writes a NOTE (was a WARNING).
* `&SYSINFO` is 0 after a PROC DATASETS RUN group that found every member it
  names; elsewhere a reference still fails loud. `%SYSFUNC(EXIST(member))`
  looks up WORK as it is when the macro processor reaches it.

* PROC FORMAT PICTURE: digit selectors (0 suppresses leading zeros, 1-9
  keep them), the default multiplier from the decimals of the picture,
  `MULT=`, `PREFIX=` (also for a range of negative values), message
  characters, `NOEDIT`, ranges with `OTHER=[format]`; values longer than the
  selectors keep their last digits. FILL=, ROUND and DATATYPE= fail loud.
* PROC PRINT narrows the gap between columns (to 3, 2 or 1) to fit a table
  on the line; a table that does not fit with a gap of 1 (column panels)
  still fails loud. The NOTEs about data sets created and read wrap at the
  line size.
* A small PAGESIZE= that would page the log fails loud (the log's page
  headers are not implemented).
* The listing is written in pages. Every procedure starts a new page, and
  some start further pages within their output (PROC TABULATE, PROC
  UNIVARIATE, PROC FREQ, PROC COMPARE). A page begins with the page break of
  FORMDLIM=: a form feed at the start of its first line (`FORMDLIM=''`, the
  default, from the second page on), or a line of the FORMDLIM= character
  between two lines holding one blank (a one-character FORMDLIM=, the first
  page included). The TITLE lines and one blank line head every page, then
  comes the output, with no blank lines at its start or end. TITLE lines
  above the further pages of PROC FREQ and PROC COMPARE BY groups and of
  the PROC COMPARE value comparison fail loud.
  `res$listing` holds the lines of the listing file, for program and
  procedure results; `sas_listing()` and printing show the pages separated
  by one blank line. New sessions start at `FORMDLIM=''`
  (`options(sasonr.formdlim = " ")` starts them at a blank);
  `sas_settings(formdlim = )` sets it for a procedure on a data frame.
* Empty lines within the listing pages: PROC CONTENTS writes an empty line
  under the column headings of a variable table and two empty lines after
  each table (the Engine/Host Dependent Information table, which describes
  the member's file on disk, is not written). PROC MEANS separates the rows
  of two class level combinations by an empty line and the tables of two
  TYPES by two. PROC PRINT writes two empty lines between BY groups.
* Column positions in the listing:
  - PROC PRINT: the Obs field is as wide as the number of observations of
    the input data set, also when `WHERE`, `OBS=` or `FIRSTOBS=` print fewer
    (an input whose number of observations is not known, such as a view,
    fails loud); with BY and SUM the BY label of the subtotals widens it on
    every page, a BY group of one observation included, and the Obs heading
    is right-aligned over a wider field.
  - PROC PRINT: a formatted character column is as wide as its format, and
    its heading starts in the first position when the format is wider than
    the values.
  - PROC PRINT: character values lose only the leading blanks that all of
    them share (before, every value lost its leading blanks).
  - PROC PRINT: the heading of a number under a user-defined format is
    placed by the widths of its labels, not of the field; special missing
    values count as values one position wide when the heading of a numeric
    column is placed; a heading of several lines as wide as a formatted
    field is centred.
  - PROC MEANS: with `MAXDEC=` a missing STD, STDERR or VAR sits in the
    decimal point column; under `MAXDEC=2` a missing T and PRT sit in the
    decimal point columns of their own displays (a missing PRT stopped the
    step with an R error). Missing values of other statistics under
    `MAXDEC=` fail loud.
  - PROC CONTENTS: trailing blanks of a variable label no longer widen the
    variable table (its heading was centred one position too far right).
* The listing starts at NOCENTER: printed output read in the R console is
  left-aligned, without the blank margin of centred output (the HTML output
  stays centred). `OPTIONS CENTER;` in the program centres both, `OPTIONS
  NOCENTER;` neither; `options(sasonr.center = TRUE)` starts sessions at
  CENTER.
* `ODS TRACE ON;` / `ODS TRACE OFF;`: the "Output Added" lines of the PROC
  MEANS Summary and PROC PRINT tables (other tables fail loud).
* PUT of array elements (`put a[2]=` writes the element's name, `a[i]`,
  `a[*]` the values of all elements) and `PUT _ALL_;` (every variable as
  `name=value`, then `_ERROR_` and `_N_`). `PUT _CHARACTER_`/`_NUMERIC_` and
  `PUT;` fail loud.
* UPDATE master transaction; with BY: per BY group the first master
  observation with the transactions applied in order (missing values do not
  replace values, the special missing values .A-.Z do; UPDATEMODE=
  NOMISSINGCHECK replaces with missing values too), the group's other master
  observations unchanged, new BY groups from the transactions. UPDATE without
  BY, with IN= and `._` in a transaction fail loud.
* SET with POINT=: direct access by observation number (also over several
  data sets); an invalid number sets `_ERROR_` and leaves the PDV; the POINT=
  variable starts at 0 and is not written to output data sets; no
  observations-read NOTE. A step whose only readers use POINT= and that has
  no STOP statement, POINT= with BY or with data set options that select
  observations fail loud.
* Multi-dimensional arrays (`array m[2,3]`, bounds per dimension), with
  `DIM`/`LBOUND`/`HBOUND` of a dimension (`DIM2(m)`, `DIM(m, 2)`); DO OVER
  of an implicitly subscripted array (`array v v1-v4;`, index `_I_`); a sum
  statement on an array element with a constant subscript (or of a
  _TEMPORARY_ array).
* Read-only libraries: `LIBNAME ref XPORT 'file';` reads the member of a
  transport file (version 5) in SET, MERGE, PROC DATA= and data set options,
  with the attributes of its variables (lengths, formats, informats, labels)
  and special missing values; `LIBNAME ref CLEAR;`. Members are read when a
  step names them (`ref.member`) and are not part of WORK. A directory
  library (`LIBNAME ref 'dir';`) is assigned, but reading a `.sas7bdat`
  member, writing to a library, other engines and options and a transport
  file with several members fail loud.
* Implicit conversions in the DATA step: a character variable or a quoted
  string in arithmetic, MIN/MAX, AND/OR or compared with a number is read as
  a number (invalid data: missing, `_ERROR_` and the "Invalid numeric data"
  NOTE); a number assigned to a character variable is written with BEST12.
  (its rightmost characters for a shorter variable); the conversion NOTEs
  list the places, after the NOTEs of the compilation phase. Other operands
  (function results, expressions) fail loud.
* `ODS HTML FILE="path" <STYLE=HTMLBlue>;` writes the HTML document of the
  procedure output up to `ODS HTML CLOSE;` to that file (other ODS HTML
  options, a directory that does not exist and a destination left open fail
  loud).
* `%SYSFUNC(GETOPTION(ENCODING))` returns the session encoding, UTF-8; other
  options of GETOPTION fail loud.
* `sas_script()` of a program with `%INCLUDE` runs the included steps once
  (the statement itself is no longer replayed).
* MERGE without BY (one-to-one): the n-th observation of each data set;
  the variables of a data set whose observations are all read are missing.
* A character variable read by SET or MERGE takes the length it has in the
  step (a LENGTH statement before the SET or MERGE), padded or truncated
  (it kept the data set's length before).
* DATA step hash objects: `DECLARE HASH` (also `DCL`) with `dataset:`,
  `ordered:` and `hashexp:`, the methods DEFINEKEY, DEFINEDATA, DEFINEDONE,
  ADD, FIND, CHECK, REPLACE and REMOVE (also with `key:` and `data:`
  arguments) and the
  NUM_ITEMS attribute, in the value of an assignment, in an IF condition or
  as a statement. FIND copies the data variables into the PDV; a key that is
  not there returns 160038, ADD of a key that is there 160036, REMOVE of a
  key that is not there 160032; REPLACE of a key that is not there adds it.
  OUTPUT(DATASET:) of an object with `ordered: 'a'` or `'d'` writes its data
  variables in key order (the keys without DEFINEDATA; `definedata(all:
  'yes')` with DATASET:). A DECLARE that runs again makes a new, empty
  object. DECLARE HITER over an ordered object: FIRST, LAST, NEXT and PREV
  copy the data variables of the entry; NEXT before FIRST starts at the
  first entry, past the last one the call returns 160038 and the next NEXT
  starts over. OUTPUT or an iterator without ORDERED:, SUMINC:, a
  failing method call statement and a method call in an expression that also
  reads variables fail loud.
* The row-by-row (L3) code of a DATA step shows the step's statements: the
  per-step state (the PDV prototype, reset values, OUTPUT buffers, error
  dump) is one object made by `sas_step_state()`, each SET or MERGE
  statement reads with `pdv <- sas_set_next(.r, pdv)` or `sas_merge_next()`,
  an iteration runs in `sas_iter_run({ ... })` and ends with
  `if (sas_iter_done(.st, .status)) break`. DO loops with constant bounds are
  `while` loops, DO UNTIL without CONTINUE tests after the body, an empty
  OTHERWISE writes no empty `else`, and `_ERROR_` is synced once per
  iteration when the step neither reads it nor writes lines of its own.
* Each SET and MERGE statement of a DATA step reads with its own reader:
  several SET statements (the step stops at the first end of file), SET or
  MERGE in an IF branch, `if 0 then set ds;` (the variables without a read)
  and DOW loops (`do until (last.id); set ds; by id; ... end;`, also DO
  WHILE). A BY statement belongs to the SET or MERGE statement before it,
  also inside a DO loop; FIRST. and LAST. variables start at 1, END= and IN=
  variables at 0. A SET with BY
  reads one observation ahead, which the observations-read NOTE counts; a
  SET that never ran writes no such NOTE. BY statements in IF or SELECT
  blocks, BY statements with different variables in one step, several MERGE
  statements and a WHERE statement with several readers fail loud.
* The line a macro generates is echoed under its NOTE without the leading
  blanks of the macro text, also when the macro generates a whole step.
* INPUT: invalid data on a line of a record that the error lines do not show
  adds the two NOTEs about errors outside the printed range.

* The R code of `sas_translate()` and `sas_script()` (also the tidy form) is
  laid out like the air formatter writes it: an expression that fits in 80
  columns stays on one line; a longer call puts one argument per line, a
  pipeline one step per line; a `mutate()` of several columns writes one
  column per line. The code that runs is the code shown. The step calls of
  `sas_script()` follow the same layout: a call too long for the line is
  written as `s |>` and the verb on the next line, one argument per line,
  with `.sas_src` on a line of its own.
* PROC UNIVARIATE writes its printed output (without NOPRINT): the Moments,
  Basic Statistical Measures, Tests for Location, Quantiles and Extreme
  Observations tables of each analysis variable, with the mode Note and the
  Missing Values table (special missing values included), the label of a
  variable after its name, also under OPTIONS CENTER. BY, CLASS, WEIGHT and
  OUTPUT with printed output, VARDEF= and PCTLDEF=, a quantile column that
  needs the E form, skewness or kurtosis whose last digits depend on the
  order of the sums fail loud.

* A session now starts at OPTIONS CENTER, the SAS default (it started at
  NOCENTER): each title line, procedure title and table heading is centred on
  its own, each table as a whole, and BY lines are written between dashes.
  This covers PROC PRINT (with its N line), PROC MEANS, PROC FREQ with its
  statistics tables, PROC TABULATE, PROC CONTENTS (also the CONTENTS
  statement of PROC DATASETS) and PROC SQL. The option
  `sasonr.center = FALSE` (or the environment variable `SASONR_CENTER=FALSE`)
  starts sessions at NOCENTER. `sas_html()` centres the titles and the tables
  under CENTER and writes them on the left under NOCENTER (it used to centre
  the titles only).
* PROC PRINT column positions: a formatted number's field is the format
  width and its heading is right-aligned; an unformatted number (and Obs) is
  centred rounding up, a character column rounding down; an unformatted
  column whose values are rounded to two decimals because of their magnitude
  is laid out like a formatted one; the heading of a character column whose
  values are of uneven widths starts in the first position (columns up to 16
  wide; wider ones fail loud); a number under a user-defined format is laid
  out as text; character values are written without their leading blanks; a
  formatted number keeps the blanks its format writes after it (PERCENT.);
  a missing value of an unformatted number sits in the decimal
  point column; headings of several lines follow the same rules. Before,
  headings and fields could sit a position or more to the left or right of
  their place.
* PROC FREQ: in a crosstabulation the column variable heading starts at
  least five blanks after the row variable heading; the values of a number
  under a user-defined format are left-aligned in a one-way table (the
  heading stays right-aligned); the "Frequency Missing" line is centred under
  the table rounding up.
* PROC CONTENTS: the Len column widens for lengths of more than three
  digits; a variable table wider than LINESIZE (long labels) fails loud.
* PROC SQL: a column label with blanks wraps word by word at the width of the
  column or of its longest word (it was cut in two lines only); a report
  wider than LINESIZE fails loud (it was written wider than the line, where
  the columns are narrowed).
* PROC MEANS: the "Analysis Variable" heading is centred over its table (it
  started in the first position).
* PROC FREQ statistics tables are laid out column for column: the CMH
  summary, the common odds ratio and relative risks, the Breslow-Day test,
  the risk estimates, the odds ratio and relative risks, the confidence
  limits of RELRISK / RISKDIFF CL= and the exact chi-square tests had their
  columns separated by single blanks; their headings, the "Chi-Square Test"
  heading of a one-way table and the binomial headings are centred over their
  tables, and the "Test" heading of TESTP= / TESTF= sits over its column.
* PROC CONTENTS: the headings "Variables in Creation Order", "Alphabetic List
  of Variables and Attributes" and "Sort Information" are centred over their
  table (they started in the first position).
* PROC CONTENTS SHORT no longer writes the data set attributes (only the list
  of variables).
* PROC CONTENTS: the second column of the data set attributes is 57
  characters wide (it was 56, so the third column started one position early).

* PROC PRINT headings from variable names: a name without a
  lowercase-uppercase change whose piece is still longer than the column
  splits again at an underscore (`abcd_efgh_ijkl` on three lines; it was
  written on two). A name with one lowercase-uppercase change splits there
  only when it is longer than its values and than 4 characters (`AbCd` was
  split); a name with several such changes that is wider than its values
  now fails loud (it was split at one place).
* ODS RTF: a PROC PRINT table wider than the page is split into column
  groups, each a table of its own; the groups are balanced (each takes
  columns up to the average of the page width and the table width per
  group), and a column is at most half the page wide. The Obs column or a
  single ID variable starts every group, each group ends with its own N line,
  and each BY group is split on its own. A split table with several ID
  variables or sum rows still fails loud.
* An ARRAY of existing character variables now keeps the length a LENGTH
  statement gave them: storing through an element reference (`c{j} = ...`)
  no longer cuts the value to 8 characters. An array of character variables
  of different lengths fails loud.
* The Dw.p format: the value is rounded to a number of decimals that depends
  on the width, p (3 when omitted), the sign and the magnitude of the value,
  so that values of one magnitude line up on the decimal point. Widths 6 to
  14 and p = 1, 2, 3, 4 or 6 are supported (a value that needs the E form is
  written as BESTw. writes it); other widths and p values fail loud. Until the format registry lists
  it, the format runs with `options(sasonr.strict = FALSE)` only.

* PROC PRINT LABEL: a label of three to five words that is wider than the
  column is written on at most three lines, at the narrowest width that
  allows it (a longer label still fails loud). A variable name with an
  underscore and a lowercase-uppercase change that is wider than its values
  (such as an AUTONAME name) fails loud: the places where such a name is
  split are not implemented yet.
* PROC SQL reads `DICTIONARY.COLUMNS` and `DICTIONARY.TABLES` (and the
  views `SASHELP.VCOLUMN` / `SASHELP.VTABLE`) for the WORK members, data
  sets and views: a query must restrict `libname = 'WORK'`, and the TABLES
  columns that depend on the host (dates, sizes, pages, encoding ...) fail
  loud. Other DICTIONARY tables fail loud.
* The `LABEL=` data set option on a DATA step output data set sets its
  label (PROC CONTENTS, DICTIONARY.TABLES).
* PROC PRINT of a table wider than LINESIZE fails loud (sasonr wrote the
  lines longer than LINESIZE; SAS stacks the headings or splits the columns).
* A word or a number that starts no statement in open code (`foo;`, `1;`),
  and an unresolved macro call at the start of an open-code statement that
  ends with `;` (`%nosuch;`, `%nosuch(1, 2);`, with its WARNING), write
  ERROR 180-322 and start syntax-check mode at the next DATA step (none
  under NOSYNTAXCHECK); the program may also end there. They failed loud.
* PROC UNIVARIATE: `NOPRINT` with `OUTPUT OUT=` for one or several analysis
  variables, with BY and one CLASS variable, `VARDEF=`, `PCTLDEF=`,
  `PCTLPTS=` with `PCTLPRE=` and `PCTLNAME=`, and
  34 statistics (N NMISS NOBS MEAN SUM STD VAR SKEWNESS KURTOSIS SUMWGT MAX
  MIN RANGE the quartiles and P1-P99 QRANGE MODE CSS USS CV STDMEAN T PROBT
  MSIGN PROBM SIGNRANK PROBS). The OUT= columns follow a fixed order
  (by statistic, then variable), carry SAS's labels, and the data set has
  type OUT and the label "Selected Summary Statistics" (with the percentile
  definition when a percentile is requested); the step writes no
  observations-read NOTE. WEIGHT gives the weighted N, SUM, MEAN, VAR, STD,
  CSS and USS (other statistics with WEIGHT fail loud). Printed output,
  FREQ, ID, PCTLPTS= with TO / BY or WEIGHT, the
  robust and normality statistics, and a signed rank test of more than 20
  nonzero differences fail loud.
* PROC FREQ: a TABLES OUT= data set has the label "Frequency Counts and
  Percentages".
* PROC TABULATE: numbered variable lists (`v1-v30`) in the VAR and CLASS
  statements, and as the whole content of parentheses in a TABLE dimension
  (`(v1-v30)*sum`); other variable list forms still fail loud. A table without a row dimension
  that is wider than the line is split into panels in the listing, as one
  with a row dimension.
* PROC FREQ crosstable headings: a row variable heading longer than the
  row label column stays on one line with the column heading (five blanks
  between them) when both fit the table width, else the column heading goes
  to the next line; a row value longer than 16 characters is written in
  pieces of 16 on the statistic lines (sasonr put the column heading on the
  next line and widened the column).
* PROC SQL `CREATE TABLE` records sort information that PROC CONTENTS
  shows: `ORDER BY` of result columns (by name, alias or position, with
  `DESC`), `GROUP BY` of one result column and `SELECT DISTINCT` of one
  column (with the sort option NODUPKEY when the rows are unique by it), and
  `UNION` of one column ordered by it. Query shapes whose sort information
  is not supported make PROC CONTENTS of the table fail loud. PROC CONTENTS
  also writes `Character Set ASCII` (it wrote ANSI), the `Sort Option
  NODUPKEY` line, and the names after `DESCENDING` as stored.
* PROC FREQ: `RELRISK(CL=)` together with `RISKDIFF(CL=)` on a 2x2 table
  (CL= alone in both) writes both confidence-limit tables, in the listing
  and in ODS HTML.
* The WHERE line of the "observations read" NOTE longer than LINESIZE
  breaks before the word that does not fit, every line but the
  last at most LINESIZE - 1 columns, continuation lines indented by 6, a
  word too long for a line cut at LINESIZE - 6 (sasonr wrote it on one
  line). A PUT of one value wider than LINESIZE writes it cut every LINESIZE
  characters; a wider value after other items fails loud.
* `sas_script()`: a step on whose lines the macro processor wrote a WARNING
  (an unresolved `&name`) is kept as SAS text in the trace, so running the
  script writes the WARNING again.
* `CALL EXECUTE` in a DATA step: the text is queued and runs after the
  step, with "NOTE: CALL EXECUTE generated line." and the `N + text` echo
  of each generated step. Text made of DATA and PROC steps that end with
  `RUN;` or `QUIT;` is supported. Macro code in the argument runs at the
  call (`%LET`, `%PUT` between the step's PUT lines, macro calls); the text
  it generates is queued, and macro code that generates none writes "NOTE:
  CALL EXECUTE routine executed successfully, but no SAS statements were
  generated.". An entry without text keeps its number. A macro call kept
  by `%NRSTR` runs when its entry runs (one echo line for the entry). An echo longer than LINESIZE breaks at the blank before the
  word that does not fit, the lines after it starting in column 1; a word
  longer than LINESIZE starts a new line and is cut. Other
  macro quoting, a numeric argument, an ERROR in an
  entry with more than one step fail loud; an ERROR in a one-step entry
  stops that step and the queue goes on. `sas_translate()` keeps such a program as SAS text from the
  step with `CALL EXECUTE` on.
* `options(sasonr.start_time = <POSIXct>)` sets the session start time that
  the automatic macro variables SYSDATE, SYSDATE9, SYSDAY and SYSTIME
  report, so a program that branches on `&SYSDAY` gives the same result on
  any day.
* A DATA step whose statement is ignored after a syntax ERROR (ERROR
  76-322, e.g. `PUT()` without a format: ERROR 388-185) compiles on: the
  ignored assignment leaves its target numeric, the type conversion NOTE of
  the later statements is written, and a later character format on a
  numeric variable writes its WARNING and ERROR 48-59 at its own line. In
  PUT, a character format on a numeric variable writes the WARNING; `$w.`
  writes the value with `w.`, `$QUOTE.` and `$CHAR.` stop the step with
  ERROR 48-59.
* `$QUOTEw.` with a width too small for the text cuts it at the width: a
  doubled quote that the cut would split is dropped, and `$QUOTE1.` writes a
  blank (an Unsupported error before).
* `ODS RTF FILE="path";` and `ODS RTF CLOSE;` write the RTF document of
  the PROC PRINT and PROC TABULATE tables (default style) when the
  destination closes. PROC TABULATE: merged row titles and headings, class heading rows
  anywhere in the row dimension, the
  page text of a page dimension (one section per page), the same width rule
  as PROC PRINT, a column heading over several columns setting a minimum
  width for each of them. A table wider than 9322 twips (it may be split
  into column groups) and characters whose advance is not known are an
  Unsupported error. PROC PRINT: the
  table rows, borders, heading and row-header styles, BY lines, SPLIT= line
  breaks and the column widths (from the character advances of the
  default fonts); the N line sets a minimum width for each column it spans
  (also with BY). Other procedures, options of the ODS RTF statement, titles
  in the document, and a destination left open at the end of the program are an Unsupported
  error.
* PROC PRINT supports `OBS=`, `N`, `LABEL`, `SPLIT=` and the ID, BY, SUM and
  SUMBY statements: one page per BY group with its byline, observation
  numbers that continue across pages, subtotals per BY group and the grand
  total. Each value field is as wide as
  its widest entry and centred under the heading. Several BY variables with
  SUM, SUMBY other than the BY variable, N together with SUM, a label of more
  than two words without `SPLIT=`, an ID variable that is also a BY variable,
  BY on unsorted data, VAR options and `DOUBLE` are an Unsupported error
  (`DOUBLE` was accepted and ignored before).
* The ODS table class is now `sasonr_ods_table`, like the other classes of
  the package.
* PROC TABULATE supports the BY statement (each BY group on its own page
  under the titles and its BY line, percentages per group, `#BYVAL(var)` in a
  title) and the percentages COLPCTN, ROWPCTN, REPPCTN, PAGEPCTN, COLPCTSUM,
  ROWPCTSUM and `PCTN<var>` / `PCTSUM<var>` with class variables as the
  denominator. A table of several panels can now have a page dimension.
* PROC TABULATE `CLASSDATA=` (with or without `EXCLUSIVE`), the CLASS option
  `PRELOADFMT` with the TABLE option `PRINTMISS`, and `PRINTMISS` when every
  combination of levels occurs: the levels of the CLASSDATA= data set and of
  the format ranges join the levels of the data in internal order; a level
  without observations has N 0. These options with more than one CLASS
  variable, with BY or OUT=, with ORDER=, DESCENDING or MISSING, or with a
  format range that is not one value are an Unsupported error.
* PROC TABULATE `OUT=` writes the same data set as `ODS OUTPUT Table=` (one
  column builder for both); OUT= with BY, with data set options or with an
  ODS OUTPUT request in the same step is an Unsupported error.
* PROC TABULATE `ORDER=FREQ` puts tied levels in data order (the order of
  their first observation); ties under `ORDER=FREQ` with `DESCENDING` are an
  Unsupported error.
* `sas_tabulate_df()` and `sas_transpose_df()` run one
  procedure on a data frame without a program and return its ODS table
  (or the output data set of PROC TRANSPOSE). They call the computation that
  `sas_run()` calls for the same step, with the specification from the same
  parser and builder, so the values are the same. `sas_log()` and
  `sas_html()` are S3 generics with methods for these results;
  `as.data.frame()` drops the table attributes.
* `%SYSFUNC` accepts BAND, BYTE, CONSTANT, COUNT, COUNTW, PUTC, RANK,
  REPEAT, REVERSE, and the clock functions DATETIME, TIME and TODAY, now
  supported in the macro context (function registry); DATETIME and TIME are
  zero-argument calls there like TODAY.
* PROC FREQ BINOMIAL(EXACT) gives the exact (Clopper-Pearson) confidence
  limits, as CL=EXACT; before, it ran the exact binomial test (which is the
  EXACT BINOMIAL statement) and kept the Wald limits. BINOMIAL(CORRECT)
  applies the continuity correction to the Wald limits and to the test
  also without CL= (before, it was ignored there), with the footnote of the
  listing.
* PROC FREQ CHISQ together with BINOMIAL for a one-way table writes the
  chi-square test, then the binomial block, then the sample size once,
  whatever the order of the options; before, the chi-square test was left
  out.
* PROC FREQ TABLES / NOPRINT suppresses only the frequency and
  crosstabulation tables: the statistics requested (CHISQ, FISHER, the
  multiway CMH summary, BINOMIAL) are written; before, the request wrote
  nothing. A step whose requests are all NOPRINT without statistics or
  OUT= writes the NOTE that processing terminates and reads no data.
* PROC FREQ runs on the same PROC pipeline: its one-way and two-way tables
  are ODS tables (OneWayFreqs, CrossTabFreqs with one row per cell and per
  total, in `$ods`), so are the CHISQ and FISHER results of a two-way table
  (ChiSq, FishersExact), RELRISK (RelativeRisks, RelRiskCL), RISKDIFF
  (RiskDiffCol1, RiskDiffCol2, PdiffCLs), BINOMIAL (Binomial, BinomialCLs,
  BinomialTest), the one-way chi-square test (OneWayChiSq), NLEVELS (NLevels)
  and the multiway CMH summary (CMH, CommonRelRisks, BreslowDayTest), and `sas_freq_df()` returns them for a data frame.
  The stratum crosstabulations of a multiway request and the LIST table
  are ODS tables too (CrossTabFreqs, List).
* `sas_html()` draws the PROC FREQ one-way tables, crosstabulations (with
  the cell-statistics legend), the chi-square table, Fisher's exact test
  (2x2), the column risk estimates of RISKDIFF, the odds ratio and relative
  risks of RELRISK, the confidence limits of RELRISK(CL=) and RISKDIFF(CL=), the BINOMIAL tables, the one-way chi-square test,
  NLEVELS, the stratum crosstabulations of a multiway request and the
  statistics of each stratum, the LIST table and the multiway CMH summary,
  as in the HTML destination. It is an Unsupported error, naming the procedure and its SAS
  line, when the HTML destination received output that has no HTML view
  yet (PROC PRINT, the other PROC FREQ tables, n-way and LIST tables);
  before, that output was left out of the document.
* The trace of a run (`sas_script()` of a `sas_run()` result) keeps what a
  macro invocation writes with %PUT outside its steps, with the new verb
  `sas_macro_put()`; before, those lines were missing from the script's log.
* The PROC verbs take `line` as one line per statement (the PROC statement
  first), and `sas_script()` passes it when statements share a line, so the
  messages that name a line inside the step name the program's line.
* A translation without a run (`sas_translate()`, `sas_script()`) applies
  the KEEP=, DROP= and RENAME= options of a PROC MEANS OUTPUT data set to
  the variables it gives the following steps; before, a later step could
  select `_TYPE_` and `_FREQ_` that KEEP= had removed.
* The `lang` of a `sas_script()` DATA step node runs a step whose
  vectorised code falls back to row-by-row execution; before, it failed
  with "bad value" (the generated `function` call lacked its srcref element).
* `sas_proc_print()` and `sas_proc_tabulate()` are step verbs too, and
  `sas_script()` writes PROC PRINT and PROC TABULATE steps with them.
* `sas_proc_freq()` and `sas_proc_transpose()` are step verbs like
  `sas_proc_sort()` and `sas_proc_means()`: they take a session, the options
  of the PROC statement and one argument per statement, and `sas_script()`
  writes PROC FREQ and PROC TRANSPOSE steps with them. The run-time helpers
  that had these names until now are internal.
* `ODS OUTPUT Table=` (or the path `Tabulate.Report.Table=`) before a PROC
  TABULATE step writes the table as a data set: the CLASS variables, then
  `_TYPE_`, `_PAGE_` and `_TABLE_`, then one column per analysis variable
  and statistic (`v_N`, `v_Mean`, `v_Sum`, `v_PctN_00_v`; `N` without an
  analysis variable), one observation per class-level combination. N, MEAN,
  SUM and PCTN with one TABLE statement are supported; other statistics,
  `F=`, labels in the TABLE statement, KEYLABEL, a LABEL statement, CLASS
  options and an ODS OUTPUT statement inside the step are an Unsupported
  error.
* PROC TABULATE tables reach the HTML document of `sas_html()` while the
  HTML destination is open: heading rows and the corner cell in `<thead>`,
  row titles spanning their sub-rows, N and NMISS without decimals, one table
  per page of the page dimension under its page text. A heading or MISSTEXT
  longer than its column, a `BOX=` text in the corner and `F=` on an N or
  NMISS cell are an Unsupported error of `sas_html()`; the listing is still
  written.
* PROC TABULATE prints its tables to the listing: one, two and three
  dimensions with crossing, concatenation, `ALL`, labels, `F=`, `BOX=` and
  `MISSTEXT=`, the row-title area of LINESIZE/4, wrapped headings, column
  panels with `(Continued)` and one table per page of the page dimension.
  The table objects are kept in the result's `ods` list. `CLASS / MISSING`
  applies to the variables of its own CLASS statement. Layouts outside these
  rules (and, in strict mode, the statistics not yet in the PROC statistics
  registry) are an Unsupported error.
* In-stream data start on the line after the `DATALINES` (`CARDS`, `LINES`,
  `DATALINES4`, ...) statement. Blanks and `/* */` comments may follow the
  statement on its line; any other text there is now an Unsupported error.
  Before, that text and the rest of the program were taken as data and the
  steps after it were silently skipped.
* Readability passes for the code of vectorised DATA steps (option
  `sasonr.passes`, see `?sas_translate`): a retained numeric variable set only
  at `FIRST.` of a BY group from a column is written as one grouped value per
  BY group (`group_by()`, `dplyr::first()`, `ungroup()`) instead of the
  carry-forward helper, and `FIRST.`/`LAST.` columns that nothing reads are no
  longer created. `sas_run()` and `sas_script()` use the same code; with
  `options(sasonr.passes = character())` the code is unchanged.
* The `level`, `on_error` and `scope` arguments of `sas_run()`,
  `sas_translate()` and `sas_macro_vars()` take their exact values only
  (`rlang::arg_match()`); an abbreviation such as `level = "L"` is an error.
* Internals: the code generator builds its R calls with rlang
  (`call2()`, `expr()`, `sym()`, `exec()`), package-held numbers and lists go
  through vctrs (`vec_cast()`, `list_unchop()`, `vec_rbind()`), and row-wise
  function calls use purrr, a new dependency.
* `sas_run()` runs a SAS program given as text and returns the log, the
  listing and the WORK data sets; `sas_translate()` shows the R code that is
  generated for each step. `sas_lex()`, `sas_parse()`, `sas_parse_expr()` and
  `sas_analyze()` expose the lexer, the parser and the static analysis.
* `sas_script()` writes the translation of a program (`sas_translate()`) or
  the trace of a run (`sas_run()`) as an R script: one step verb per SAS step
  (`sas_data_step()` with the generated code of the step, `sas_proc_sort()`
  and `sas_proc_means()` with the options the program gave, `sas_proc_sql()`,
  `sas_proc()`, `sas_options()`, `sas_title()`, `sas_global()`), each running
  its step in a session; macro code whose result is known only at run time is
  kept as SAS text in `sas_deferred()`. `tidy = TRUE` writes vectorised DATA
  steps as dplyr pipes on R variables (with `library(tidylog)`;
  see `sasonr_tidy_log()`) and keeps a session only for the other steps.
  `sas_work(trim = FALSE)` and `sas_session_add()` move data sets between R
  and a session. The internal PROC MEANS helper is now `sas_rt_proc_means()`.
* `sas_check()` lists every unsupported feature of a program before anything
  runs (step, line, feature), where `sas_run()` stops at the first one. A step
  that uses a macro variable set only at run time (CALL SYMPUT, `INTO :`) is
  reported as checked when the program runs.
* `sas_session()` creates a persistent session. Successive
  `sas_run(code, session = s)` calls are submissions to that session: WORK
  data sets, macro variables and macro definitions, user formats, `OPTIONS`,
  titles and filerefs carry over. `sas_work()`, `sas_meta()`,
  `sas_macro_vars()`, `sas_log()` and `sas_listing()` read a session;
  `sas_session_close()` closes its PROC SQL connection. A submission to a
  session that is already running one is refused. The Architecture article
  lists the state that does not carry over between submissions (syntax-check
  mode, PRXPARSE numbering, log line numbers, PROC SQL left open).
* There is no default session: function-layer calls outside `sas_run()` keep
  no hidden state. PRXPARSE ids need `session =`
  (`sas_f_prxparse(re, session = s)`); pattern texts work without one.
* `sas_export_work()` writes the WORK data sets of a result as CSV files
  together with a table of variable attributes.
* The exports are explicit: the user API plus the run-time helpers that
  translated code calls (documented as internal). `sas_format()` and
  `sas_fmt_best()` are internal; use `sas_f_putn()` and `sas_f_putc()`, which
  take the format as text and check it. The PROC SQL helpers `sas_f_cvt_*()`
  and `sas_f_sql*()` are internal exports as well, and `sas_titles_once()` and
  `sas_untranslated()` are new internal exports.
* Translated code calls only base R, package-prefixed functions and the
  exported helpers. The code of PROC SQL and PROC DATASETS steps, which
  sasonr runs itself, is a call of `sas_untranslated()` that stops with
  `sasonr_unsupported`; the `sas_translate()` page describes the environment
  in which the code of a step is evaluated.
* SASHELP members are read from the directory given by
  `options(sasonr.sashelp_dir)` or the environment variable
  `SASONR_SASHELP_DIR` (`<member>.sas7bdat` with its column attributes in
  `<member>_meta.csv`, or a built `.rds`). sasonr ships no SASHELP members;
  without a directory every SASHELP member is missing and fails loud.

## The log

* `$log` of a result shows the program lines with their
  numbers (long lines continued on `!` lines at `LINESIZE`), each step's
  messages after its lines, compile-time ERRORs after their line with an
  underscore marker and the error number. `OPTIONS SOURCE` and `NOSOURCE`
  turn the echo on and off.
* `$log` of a result and `sas_log()` now carry the source echo (before:
  the messages and PUT output only, which `sas_log(x, echo = FALSE)` gives).
  The first argument of `sas_log()` is now `x` (a result or a session);
  `sas_log(session = s)` still works.
* `sas_log(x, format = c("plain", "ansi", "html"), echo = TRUE)` gives the
  log of a result or a session as plain text, as text coloured for the
  terminal (ERROR red, WARNING green, NOTE blue, with a summary line), or as
  HTML with CSS classes (`sas-note`, `sas-warning`, `sas-error`, `sas-put`,
  `sas-src`; style sheet in `system.file("css", "sasonr.css", package =
  "sasonr")`). `echo = FALSE` gives the messages and PUT output only.
* `print()` of a result shows the coloured view in a terminal with colours;
  `options(sasonr.log_style = "plain")` turns it off.
* `$log_events` of a result is a tibble of the log events (kind, message id,
  step, place, text, program line) behind every view.
* A numeric variable as an operand of `||` in a DATA step now gives the NOTE
  "Numeric values have been converted to character values" with the place of
  the variable. A numeric constant or expression as an operand of `||` fails
  loud (unsupported).
* A DATA step with a SET, MERGE or INPUT statement now stops at the first
  iteration that ends without executing one, whatever the condition that
  skipped the read: that iteration completes (its OUTPUT statements run, and
  DELETE or a subsetting IF drops its observation), then the log shows
  "NOTE: DATA STEP stopped due to looping." (before the observations-read
  NOTEs). A STOP statement in that iteration ends the step without the NOTE.
  A reading statement in a DO loop or a SELECT group, or a RETURN
  statement in the step, fails loud when such an iteration happens.

## Errors and fail-loud behaviour

* Features that sasonr does not support raise a condition of class
  `sasonr_unsupported` with the SAS line instead of being approximated.
* Error model: `sas_run(on_error = c("sas", "abort"))`, default `"sas"`
  (option `sasonr.on_error`). After an ERROR in the program the step is not run and
  syntax-check mode (OBS=0), the documented behaviour of batch jobs, applies
  to the rest of the program: DATA steps create empty data sets, global
  statements and macro code still run, PROC SQL errors set NOEXEC for that
  PROC SQL only, and `SYSERR` and `SYSCC` are set. The result has
  `status = "error"`, `errors` and `error_line`. `sasonr_unsupported` always
  aborts. Calls of names that are not SAS functions give ERROR 68-185;
  unknown SET options are syntax errors.
* In syntax-check mode the TITLE statements of a PROC step and the OPTIONS
  statements of PROC DATASETS are executed; PROC CONTENTS runs (listing, OUT=
  with 0 observations); PROC SORT OUT=, PROC FREQ TABLES OUT= and PROC APPEND
  create a new output data set with 0 observations and 0 variables and keep
  an existing one; PROC MEANS stops with SYSERR 1012; PROC SQL writes the
  NOEXEC NOTEs, sets SQLOBS and SQLRC to 0 and ends with SYSERR 1012; the
  other steps set SYSERR to 3; a DATA step does not replace an existing data
  set. PROC TRANSPOSE with DATA=, a new OUT= data set and a VAR statement runs
  on its input with 0 observations. Other forms of PROC TRANSPOSE, PROC
  FORMAT, PROC SUMMARY and other combinations fail loud.
* An ERROR in a global statement is not handled like a step ERROR: for
  `LINESIZE=` set to a name other than MAX outside a step, sasonr writes
  `ERROR 18-12`, sets SYSCC to 1012 and enters syntax-check mode at the next
  DATA step unless `OPTIONS NOSYNTAXCHECK` comes first. Other ERRORs in
  global statements fail loud.
* The empty data sets left by a failing step are derived from the parsed
  step (types, lengths, LENGTH, RETAIN, ARRAY); when they cannot be derived,
  sasonr fails loud.
* **Strict mode** (`options(sasonr.strict = TRUE)`, the default): a program
  that uses a function, format, informat or procedure statistic whose status
  is `approximate` (the last bits of numeric results may not be exact) or
  `unsupported`, or a function in a context in which it is not supported
  (DATA step, WHERE, PROC SQL, `%SYSFUNC`), stops with a condition of class
  `sasonr_strict_error` (a subclass of `sasonr_unsupported`). With
  `options(sasonr.strict = FALSE)` such features run: the log of the
  submission ends with one NOTE that lists the approximate features used,
  and each feature signals one warning of class `sasonr_strict_warning` per
  submission. Arguments
  outside the domain in which a function's results are exact go through the
  same gate. `PUTN`, `PUTC`, `INPUTN` and `INPUTC` check the format they name
  at run time. See `?sasonr_strict`.
* Feature statuses (`supported`, `partial`, `approximate`, `unsupported`,
  `not_comparable`) are available through `sas_feature_registry()` and
  `sas_proc_stat_registry()`.
* sasonr targets SAS 9.4 and has one behaviour.

## DATA step

* A DATA step can be written as R code: `sas_data_step()` with `set` or
  `merge` (and `by`, `end`, `dow`) takes a function of one data frame that
  ends with `sas_step()`. This form is still being designed; its pieces
  other than those below are internal for now.
  - New `sas_data_output()`: the OUTPUT statement (`keep`, `drop`, `attrs`,
    `.when`), once per output data set.
  - `.sas_src` is optional. Without it the log has the step's messages
    without line, column and source echo, and a data error also gives an R
    warning of class `sasonr_data_error`.
  - Character values reach the function with their trailing blanks; new
    `sas_eq()` compares values as the `=` operator does.
  - The output columns are put in the order of the program data vector, and
    `sas_attrs()` lists only the attributes that statements give.
  - `dow = TRUE`: a DO UNTIL (LAST.x) loop; the function summarises each BY
    group and the other variables take the values of its last row.

* New `sas_cumsum()`: the running total of a sum statement (`total + x;`).

* The sum statement adds in row order in double precision in vectorised
  code too (it used extended precision, so a long sum could differ in the
  last bit). A SUM function or sum statement whose addition overflows fails
  loud.

* A numeric arithmetic expression as an operand of `||` is converted to
  character text, the conversion NOTE giving the place of its operator (a
  prefix `-`, `+` or NOT at that operator). The places of one line are listed
  in column order. A constant, function call or comparison operand still
  fails loud.

* Lengths and other integer tokens: ATTRIB LENGTH= no longer reads `$8.5`
  as 85 (a fractional length is truncated, `$8.5` is 8); a numeric length
  is range-checked on the value as written (`8.5` is an error, `3.5` is 3),
  also in LENGTH. A fractional ARRAY dimension or initial-value repetition,
  INPUT end column, INPUT `#n` pointer and FILE LRECL= is a syntax error. A
  PUT item wider than the FILE LRECL fails loud.
* `VLENGTH()` of a numeric variable returns its declared length (3 to 8).
* Hand-written lexer (strings, comments, name, date and hex literals,
  special missing values, DATALINES blocks, macro tokens), recursive-descent
  statement parser and Pratt expression parser with the SAS operator
  precedence. The AST keeps the program as written.
* DATA steps are compiled to R code at three levels: vectorised `dplyr`
  code (L1), grouped vectorised code for recognised patterns such as BY
  groups with `FIRST.`/`LAST.`, `RETAIN` accumulators, baseline
  carry-forward and unconditional `LAG` (L2), and an explicit row loop that
  follows the DATA step execution rules otherwise (L3). A vectorised step that
  needs row-by-row diagnostics is re-run row by row.
* `_ERROR_` and the data error diagnostics (PDV dump in the log), SAS-style
  log NOTEs for missing values and mathematical operations, and the variable
  attribute model (length, format, informat, label, name case).
* INPUT statement pointers and modifiers, INFILE options, the FILE
  statement and `LINESIZE`.
* The declarative statements of a DATA step (WHERE, KEEP, DROP, RENAME, BY,
  the attribute statements and the output list) are collected into slots of
  an intermediate representation, and the executable statements are lowered
  to a control-flow graph. Data-flow facts on that graph decide the step
  level. The generated R code is built as R calls and evaluated directly;
  `sas_translate()` shows the deparsed text.
* Data set options (KEEP=, DROP=, RENAME=, WHERE=, IN=, FIRSTOBS=, OBS=)
  of DATA step input and output data sets, PROC DATA=, PROC OUT= and PROC
  SQL tables go through one component. An invalid option on an input data
  set is an ERROR and stops the step; an unknown variable in KEEP=, DROP= or
  RENAME= of an output data set gives a WARNING and the step completes (an
  unknown KEEP= variable leaves a data set without variables, an unknown
  RENAME= pair is ignored). IN= on PROC PRINT DATA= is ERROR 22-7. WHERE= on
  an output data set is not implemented yet and fails loud.
* A BY statement inside a DO, IF or SELECT block was ignored; it now fails
  loud.
* LEAVE inside a SELECT group leaves the SELECT, not the enclosing DO loop.
  An iterative DO evaluates its start, TO and BY values before it assigns the
  start to the index, so `do i = 1 to i;` uses the value of `i` before the
  loop.
* An assignment to `SUBSTR()` on the left of `=` is checked as its own
  context of `SUBSTR`; `CONSTANT('EXACTINT', 1E300)` stops the step with the
  step exception in a step that runs once and fails loud elsewhere.
* Dates have no 29 February in years divisible by 4000.
* Log messages that describe sasonr's own handling name sasonr as the
  subject: "NOTE: sasonr stopped processing this step because of errors.",
  "NOTE: Due to ERROR(s) above, sasonr set option OBS=0, enabling syntax
  check mode." and "NOTE: sasonr went to a new line when INPUT statement
  reached past the end of a line."
* Expressions of the DATA step, WHERE and PROC SQL are parsed with one
  operator table. sasonr treats the following as described here:
  `IN`, `NOT IN` and `IN:` bind tighter than the other comparison operators
  in the DATA step (`a <= b in (0, 5)` is `a <= (b in (0, 5))`); in WHERE,
  `-a ** b` is `(-a) ** b`, `**` binds tighter than `MIN` and `MAX`, and
  `NOT` takes a `MIN`/`MAX` operand; in PROC SQL, `^` (NOT) takes a
  comparison as its operand; colon comparisons (`=:`, `<:` ...) take part in
  comparison chains; `BETWEEN` accepts constant numeric bounds in either
  order; `||`, `LIKE` and `CONTAINS` in WHERE and PROC SQL take character
  operands only (a numeric operand is an error); `**` with invalid arguments
  (`0 ** 0`, a negative base with a fractional exponent) gives a missing value
  with the invalid-argument NOTE, and with constant operands it is folded at
  compile time; WHERE conditions are evaluated without data-error NOTEs.
  These shapes now fail loud: `NOT` as an operand of `+ - * /` in WHERE, a
  PROC SQL comparison chain that starts with a colon comparison, a chain of
  three or more links with a colon comparison, `BETWEEN` with mixed or
  descending character bounds, a function ERROR or a division by zero in a
  WHERE condition, `%'` and `%"` outside `%STR`, `%NRSTR`, `%QUOTE` and
  `%NRQUOTE`, and the remainders of a statement with a missing semicolon
  other than the supported ones.

## Macro language

* A numbered ERROR in text a macro generated writes `NOTE: Line generated by
  the invoked macro "NAME".` (the innermost macro) and the generated line with
  its marker; one on a line of an included file writes that line as
  `n         +text` with its marker. An invalid statement (ERROR 180-322) in a
  DATA step adds no variables to the data set the stopped step leaves.

* `%INCLUDE 'path';` alone on its line reads the file as if its lines
  followed the statement, also in a step and nested: they take the next line
  numbers and are not echoed (NOSOURCE2). A %INCLUDE in a program with macro
  definitions or open-code %IF/%DO, with a fileref or options, of a missing
  file, or under OPTIONS SOURCE2 fails loud.

* OPTIONS MPRINT writes the text each macro call generates, up to each
  semicolon and after the last one, as `MPRINT(NAME):   text` (NAME: the macro
  whose body wrote it), with its blanks and line breaks collapsed to one blank
  and wrapped at LINESIZE. Several blanks or a line break inside a quoted
  string fail loud.

* The macro processor interleaves with step execution: a step runs as soon
  as it is complete, so values created with `CALL SYMPUT(X)` and PROC SQL
  `INTO:` are available to the macro code that follows.
* Global statements outside a step take effect as soon as they are
  complete, before the macro code after them runs. `OPTIONS LINESIZE=MAX`
  and `NONOTES` inside PROC DATASETS or PROC SQL apply to the macro code after
  them; other in-step settings followed by a `%SYSFUNC` NOTE fail loud. The
  positive and negative forms of an option in one OPTIONS statement apply in
  the order written.
* Text generated by a macro call has the line of the call (NOTE places,
  ERROR lines and fail-loud messages).
* Automatic macro variables: `SYSLAST` and `SYSDSN` follow `_LAST_`,
  `SYSFILRC` is set by FILENAME, and `SYSCC`, `SYSRC` and `SYSFILRC` can be
  assigned with `%let`. Other automatic macro variables fail loud.
* `_LAST_`: PROC SQL CREATE VIEW sets it, INSERT, UPDATE and
  DELETE do not, APPEND sets it to BASE=, and a DATA step stopped by an
  ERROR sets it to its new output data set.
* `%SYSFUNC` NOTEs are wrapped at LINESIZE; single quotes inside `%LET`
  values hide macro triggers.

## PROC SQL

* OUTOBS=, INOBS= and LOOPS= (also in RESET) take an integer constant: `2.5`,
  `-1` or a name give ERROR 22-322 and the rest of the step is not executed.
  A GROUP BY or ORDER BY column number that is not a positive integer gives
  "ERROR: GROUP BY clause requires a positive column number." (ORDER BY
  alike); `ORDER BY -1` no longer leaves the rows unordered.
* INSERT ... SET: a column missing from a SET clause is missing in that row
  (`.` or blank), and a value of the wrong type in any SET clause gives
  "ERROR: It is invalid to assign a numeric expression to a character value
  using the SET clause." (and the character-to-numeric message) with no row
  inserted. A PROC SQL step stopped by an ERROR sets SYSERR to 1012.
* PROC SQL expressions are evaluated as R calls, without a text round trip.
* Own recursive-descent SQL parser; DuckDB runs joins and grouping, and SAS
  semantics are applied in R: missing values, remerging of summary
  statistics with the remerge NOTE, `CALCULATED`, `INTO :macro-variable` and
  `SQLOBS`.
* Computed character columns get fixed lengths (CAT functions
  of column arguments 200, of constant arguments the length of the value).
* The NOTE for an out-of-range function argument (`Invalid argument to
  function MDY. Missing values may be generated.`) is written; other function
  data-error NOTEs in PROC SQL fail loud.
* The summary functions MEAN, CSS, USS, VAR and STD are computed from
  sequential sums in row order; order-dependent statistics on rows whose
  order is not fixed fail loud unless the result does not depend on the
  order.

## Procedures

* PROC MEANS and SUMMARY with `ORDER=FREQ` keep levels with the same count
  in the order of their first observation, in the listing and in the OUTPUT
  data set; tied counts with `DESCENDING` fail loud. PROC TABULATE with
  `ORDER=FORMATTED` sorts numeric levels by their BEST12. text as it is
  written, right-aligned (`9`, `-1`, `10`, `100`); PROC MEANS and other
  built-in numeric formats fail loud when the alignment changes that order.
  The PROC MEANS listing prints a character CLASS value with its leading
  blanks, so `" a"` and `"a"` are two labelled rows.

* `ODS LISTING;` without options changes nothing: the LISTING destination of
  a batch program is already open. Before it stopped with an "unsupported"
  error. Its options (`CLOSE`, `FILE=`, `STYLE=`, ...) still do.

* PROC MEANS builds its output as ODS tables (the `Summary` table, with the
  BY groups, the titles and the column headers); the listing and the HTML
  destination render the same table. `sas_html(x, file, log = FALSE)` writes
  the procedure output of a result as an HTML document (style sheet
  `system.file("css", "sasonr.css", package = "sasonr")`). The HTML
  destination is open when a program starts; `ODS HTML CLOSE;` and
  `ODS HTML;` close and reopen it. `ODS HTML FILE=` and the other ODS HTML
  options fail loud.
* `ODS OUTPUT Summary=<data set>;` (or `Means.Summary=`) writes the MEANS
  Summary table to WORK, with its data set NOTEs. MATCH_ALL, PERSIST=,
  BY groups and the ODS actions (CLOSE, SELECT, EXCLUDE, ...) fail loud.
* Options that take an integer constant fail with ERROR 22-322 for a
  fractional value instead of truncating it: PROC MEANS MAXDEC=, FW=,
  QNTLDEF= / PCTLDEF=; PROC FREQ BINOMIAL LEVEL=, RELRISK COLUMN=. PROC FREQ
  BINOMIAL(ALPHA=) is an ERROR (ALPHA= is not a BINOMIAL suboption), TABLES
  ALPHA= and BINOMIAL P= need a number, and PROC FORMAT DEFAULT= needs a
  number. BINOMIAL P= above 1 is a percentage (`P=1.5` tests 0.015). PROC
  MEANS MAXDEC=-1, an ALPHA= outside (0, 1) and a negative WAYS value give
  their WARNING and the procedure runs.
* PROC SORT, PRINT, MEANS / SUMMARY, FREQ, TRANSPOSE, CONTENTS, DATASETS,
  APPEND, DELETE and FORMAT (VALUE / INVALUE).
* PROC MEANS / SUMMARY: sums in observation order and the moment statistics
  (CSS, USS, VAR, STD, STDERR, CV, T, KURTOSIS), computed with and without
  FREQ and WEIGHT and for the VARDEF= values DF, N, WDF and WEIGHT; T is
  capped at +-99999.99; STD and CV are reported as 0 when the variance is
  negligible against the squared mean; a negative CSS is missing. SKEWNESS,
  PRT and the confidence limits are `approximate`. MAXDEC= uses the `w.d`
  display engine; the printed table chooses its default decimals and splits
  wide tables into panels.
* PROC FREQ: tables and OUT=, the chi-square family, FISHER and EXACT
  FISHER, the 2x2 EXACT CHISQ, BINOMIAL, Cochran-Mantel-Haenszel statistics
  (SCORES=TABLE / RANK), the common odds ratio and relative risks, the
  Breslow-Day test, RISKDIFF and RELRISK (Wald, Agresti-Caffo,
  Hauck-Anderson, Newcombe and exact unconditional limits), TESTP= / TESTF=,
  MISSPRINT and BY groups. Requests outside the supported layouts fail loud.

## Functions, formats and rounding

* Faster function calls on single values, as row-by-row DATA steps make
  them: `ROUND()`, `SUM()`, `N()`, `NMISS()`, `MEAN()`, `MIN()`, `MAX()`,
  `SUBSTR()`, `LENGTH()`, array subscripts, comparisons, arithmetic and the
  checks of the `sas_f_*` wrappers take shortcuts when no value is missing.
  `ROUND()`, `ROUNDE()` and `ROUNDZ()` round a whole column in one vector
  computation, and `SUM()`, `MEAN()`, `MIN()` and `MAX()` no longer build a
  matrix; `SUBSTR()` and the storing of character values outside ASCII work
  on whole columns too. Values and notes are unchanged. purrr is no longer
  needed (moved to Suggests).

* Faster character and date functions on columns: `ANY*` and `NOT*`, `SCAN`,
  `COUNTW`, `FIND`, `FINDC`, `COMPARE`, `CATX`, `INTNX`, `INTCK` and `INPUT`
  (every informat) work on a whole vector at once instead of value by value,
  for all arguments (modifiers per row, values outside ASCII, missing values);
  numbers in `CAT`, `CATS`, `CATT` and `CATX` are written the same way. Up to
  several hundred times faster on 100,000 values; values, NOTEs and errors are
  unchanged. An infinite date or increment given to `INTNX` or `INTCK` from R
  is now an invalid argument (missing result and NOTE) instead of an R error.
  `COMPARE` pads the shorter value with blanks by its length (a backslash no
  longer counts twice), compares values outside ASCII byte by byte, folds
  only ASCII letters with the I modifier, and fails loud on values with
  control characters.
  stringi is now in Imports.

* The BESTw. format writes a whole vector at once instead of value by value.
  It is used by `PUT`, by numbers in `CAT*`, by numbers used as text (for
  example in `SUBSTR` or `LENGTH`), by `INPUT` of a numeric value, and by
  the listing and HTML output. Fixed and E notation, rounding, widths,
  special missing values and -0 are unchanged, and so are the errors for
  texts that are not supported. An infinite value from R now fails with an
  "unsupported" error instead of an R error.

* More functions work on a whole vector at once: `COMPRESS`, `CHAR`,
  `COLLATE`, `COUNT`, `COUNTC`, `DATDIF`, `DEQUOTE`, `FINDW`, `INDEXW`,
  `NVALID`, `PROPCASE`, `QUOTE`, `REPEAT`, `SUBSTRN`, `TRANSLATE`,
  `TRANSTRN`, `VERIFY`, `WEEK` and `YRDIF`, and `PROBT`, `PROBF` and `FINV`
  for central distributions. On 100,000 values they are 10 to 100 times
  faster; values, NOTEs and errors are unchanged.

* `MEDIAN`, `LARGEST`, `SMALLEST`, `PCTL`, `RANGE`, `COALESCE`,
  `COALESCEC`, `INDEX`, `MIN`, `MAX`, `N`, `NMISS`, `YEAR`, `MONTH` and
  `DAY` work on a whole vector at once. `MEDIAN`, `LARGEST`, `SMALLEST` and `PCTL` are 25 to 40 times
  faster on 100,000 rows, `COALESCE` several hundred times. data.table and
  kit are now in Imports.

* `MEDIAN` of an even number of values adds the two middle values and
  divides by 2, with one rounding; before, the last bit could differ when
  the two values were far apart. `MEDIAN(-0, -0)` is -0. When the sum of
  the two middle values overflows, `MEDIAN` and `PCTL` write the "Invalid
  argument" NOTE, set `_ERROR_` and return a missing value; before, `MEDIAN`
  returned a number and `PCTL` an infinite value.

* `MEDIAN`, `LARGEST`, `SMALLEST` and `PCTL` fail loud when the result is a
  zero picked among zeros of both signs (`MEDIAN(0, -0, 0)`): which of
  them the function returns is not documented. `MEDIAN` also fails loud
  when a value of the two middle values, or their mean, is a subnormal
  number.

* `STD`, `VAR`, `KURTOSIS` and the other moment functions called on vectors
  no longer stop when a row has fewer than four non-missing values.

* The numeric formats (`w.d`, `Z`, `COMMA`, `COMMAX`, `DOLLAR`, `DOLLARX`,
  `PERCENT`, `NEGPAREN`, `PVALUE`, `E`, `D`, `HEX16.`) and all date, time
  and datetime formats write a whole vector at once. `PUT` and the listing
  and HTML output of procedures are 20 to 70 times faster on 100,000
  values; texts and errors are unchanged. An infinite value from R in `E`,
  `TIME`, `TOD`, `HHMM`, `MMSS` or `TIMEAMPM` now fails loud instead of
  giving an R error or a wrong text.

* `TRANWRD` with a target or replacement that changes from row to row
  (`tranwrd(s, f, t)` with variables `f` and `t`) replaces each row's own
  target in vectorised steps; before, every row used the target and
  replacement of the first row. A replacement of zero length
  (`trimn(t)` of a blank `t`) is one blank; before, the target was removed.

* `TRANWRD`, `INDEXC`, `PRXMATCH`, `PRXCHANGE`, `INPUTC` and `INPUTN` work
  on a whole vector at once, and `PUTN`, `PUTC`, `INPUTC` and `INPUTN` with
  a format, width or decimals that change from row to row write or read the
  values of each combination together. On 100,000 values they are 20 to
  several hundred times faster. Values, NOTEs (one per invalid value, also
  for a direct call of `sas_f_inputc()`) and errors are those of the
  row-by-row code; when several rows fail, the error is that of the first
  of them. `TRANSLATE` with one pair of lists costs less per call.

* `PUTN`, `PUTC`, `INPUTN` and `INPUTC` with a width or decimals that change
  from row to row (`putn(x, '8.3', w)` with a variable `w`) use each row's
  width and decimals; before, such a call stopped with an R error.

* The checks of every `sas_f_*` call cost less per call (a quarter to a
  half less for a single value): the argument positions of each function
  are worked out once, when the package is loaded, and a format given as
  text is read once.

* Every call of a `sas_f_*` function goes through the same checks, whoever
  makes it: R code, a step written by hand for `sas_data_step()`, or a
  translated program. Before, a call inside a running session was checked
  only when it came from the SAS text. The checks are the feature registry
  (`sasonr.strict`), the format of `PUT()` and `INPUT()`, character
  arguments outside ASCII and the argument domain. Only the destination of
  the messages depends on where the call runs:

  | Where the call runs | Data error (invalid argument) | `sasonr.strict = FALSE` |
  |---|---|---|
  | a step of a session | NOTE in the log of the step | one NOTE at the end of the submission |
  | a step written by hand without `.sas_src` | NOTE in the log (without line and column) and one warning of class `sasonr_data_error` | one NOTE at the end of the submission |
  | plain R | warning of class `sasonr_data_error` | `sasonr_strict_warning` once per R session |

  A `sas_f_*` call inside an argument of another is checked as a call of
  its own. A message is written once per call: a check the analysis of the SAS text
  has already made is not repeated in the log. `options(sasonr.strict =
  FALSE)` remains the only switch.

* PROC FORMAT accepts special missing values in VALUE ranges: one value
  (`.A = 'Not done'`, `._ = 'Unknown'`) or a range of them (`.A-.C`). The
  ordinary missing key `.` matches only the ordinary missing value. An
  INVALUE label can be a special missing value (`'A' = .A`), and INPUT reads
  it as that value (before: it read an ordinary missing value). A range
  between a missing value and a number, a special missing key in an INVALUE
  or a character format, and a PROC FREQ level of a format that holds both
  missing and nonmissing values stop with an "unsupported" error.

* `UPCASE`, `LOWCASE` and `PROPCASE` map letters outside ASCII with the case
  mapping of a UTF-8 session (before: they failed loud). They still
  fail loud in an R session that is not UTF-8, for invalid UTF-8 bytes and for
  a letter whose other case has a different number of bytes. The `PROPCASE`
  page lists which characters start a word.
* In a UTF-8 session the length of a character variable counts bytes: a
  value is cut to its first `n` bytes and padded with blanks to `n` bytes,
  and `LENGTH`, `LENGTHN` and `LENGTHC` count bytes. A cut inside a
  multi-byte character fails loud. New `KLENGTH` counts characters (0 for a
  blank argument). Lengths taken from values (literals, R data frames,
  PROC SQL, PROC TRANSPOSE) count bytes too. Every other function, `PUT` and
  `INPUT` with a character argument that has a byte outside ASCII fail loud
  (`sasonr_strict_error`), as do CALL SYMPUT, SYMPUTX and SORTC; an INPUT
  statement reading such records is not supported.
* In a UTF-8 session `SUBSTR` counts positions and lengths in bytes; a start
  or end inside a multi-byte character fails loud, as do SUBSTR on the left
  of `=`, `%SYSFUNC(SUBSTR())` and PROC SQL calls with a value that has bytes
  outside ASCII. New `KSUBSTR` counts characters; for ASCII values it is
  `SUBSTR`, a value with bytes outside ASCII fails loud.
* `ANY*` and `NOT*` take the class of a character outside ASCII from a
  table of classes: every code point from U+00A0 to U+00FF, plus
  U+0100, U+0152, U+0391, U+4E2D and U+20AC. Among them, the multiplication
  and division signs are neither letters nor punctuation, the micro sign is a
  lower case letter, the ordinal indicators and U+4E2D are letters that are
  neither upper nor lower case, the no-break space is a space and the soft
  hyphen is not printable. U+1D11E is known to be neither a letter nor
  punctuation; its other classes and all other characters outside ASCII fail
  loud. New `ANYPRINT` and `NOTPRINT` find the first printable character
  (blank to tilde in ASCII) or the first character that is not printable.
* In a UTF-8 session more character functions accept values with bytes
  outside ASCII and count in bytes: `INDEX`, `INDEXW`, `INDEXC`, `FIND`,
  `FINDW`, `FINDC`, `VERIFY`, `COUNT`, `COUNTC`, `COUNTW`, the `ANY*` and
  `NOT*` functions, `TRANWRD`, `TRANSTRN`, `LEFT`, `RIGHT`, `TRIM`, `STRIP`,
  `COMPBL`, the `CAT` functions, `SCAN`, `SUBSTRN`, `COMPRESS`, `TRANSLATE`,
  `REVERSE` and `REPEAT`. Character lists and delimiters are sets of bytes;
  the `I` modifier and the class modifiers recognise ASCII characters only;
  `ANY*` and `NOT*` classify the characters of a table of classes
  (see above) and return the position of the first byte. A result that would leave part of a
  multi-byte character fails loud. A `CAT` result cut inside a character by a
  shorter target variable is blank, with the buffer WARNING and `_ERROR_`.
  The colon comparison (`=:`) truncates in bytes, and `$w.`, `$CHARw.` and
  `$QUOTEw.` count bytes (a cut inside a character fails loud). `%SYSFUNC`
  and PROC SQL calls of these functions, `$UPCASEw.` and the modifiers of
  `SCAN`, `COUNTW` and `FINDW` (other than `E`) with such values still fail
  loud.
* About 190 SAS functions as `sas_f_<name>()`, about 100 formats and
  informats, `PUT()` / `INPUT()` and user formats from PROC FORMAT. Missing
  and invalid arguments write the log NOTEs, set `_ERROR_` and give missing
  results; arguments are converted between numeric and character, and the
  number of arguments is checked.
* A direct call of a `sas_f_*` function from R code is checked as in a DATA
  step: approximate and unsupported functions follow `sasonr.strict`
  (`sasonr_strict_error`, or with `sasonr.strict = FALSE` a
  `sasonr_strict_warning` once per function and R session), arguments
  outside the exact input domain follow the same gate, and a data error (an invalid argument, invalid data) gives the documented
  result with a warning of class `sasonr_data_error` that carries the NOTE
  text. `sas_f_put()` and `sas_f_input()` take the format or informat as text
  (`"8.2"`) and check it against the registry.
* Every `sas_f_*` function has a reference page with the SAS syntax,
  parameter descriptions, the differences from base R and examples.
* `ROUND` rounds half away from zero with a small relative fuzz and returns
  the double nearest to the decimal multiple; `ROUNDE` and `ROUNDZ` follow
  their documented definitions. Values at the edge of the fuzz window fail
  loud.
* One display engine writes every number that becomes text: `w.d`, `Z`,
  `COMMA`, `DOLLAR`, `NEGPAREN`, `PVALUE`, `PERCENT`, the `BEST` formats,
  E notation, PROC listings and macro values. Values whose formatted text
  sasonr cannot determine exactly (some very wide decimals, long integers
  with decimals, narrow `BEST` widths, some E forms) fail loud.
* `MOD` and `MODZ` compute exact remainders; `YRDIF` supports the 30/360,
  ACT/365 and ACT/360 bases and the AGE and ACT/ACT bases where the result
  is exact; `INTCK` and `INTNX` support the `WEEKDAY`, `TENDAY` and
  `SEMIMONTH` intervals in their plain form; `EXIST()` reports WORK and
  SASHELP members, also in PROC SQL; the `$HEX` informat writes the INPUT
  NOTE and sets `_ERROR_` for invalid data.
