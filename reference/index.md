# Package index

## Run, translate and sessions

Run a SAS program, translate it into an R script, and read the state of
a session.

<!-- end list -->

  - `sas_run()` : Run a SAS program on the R engine
  - `sas_translate()` : Translate a SAS program into R (tidyverse) code
  - `sas_check()` : List the unsupported features of a SAS program
  - `sas_script()` : The translation of a SAS program as an R script
  - `sas_session()` : Create a persistent session
  - `sas_work()` `sas_work_add()` `sas_meta()` `sas_macro_vars()`
    `sas_session_close()` : Inspect a session
  - `sas_macro_symget()` : Read the value of a macro variable as text
  - `sas_macro_symget_num()` : Read the value of a macro variable as
    numbers
  - `sas_macro_symval()` : Read one macro variable value from a
    session's symbol table
  - `sas_export_work()` : Write WORK data sets as CSV files with an
    attribute table

## SAS statements

The SAS statement functions, starting with the global statement verbs.

<!-- end list -->

  - `sas_options()` `sas_title()` `sas_footnote()` `sas_libname()` : Set
    system options, titles, footnotes and librefs in a session

## Steps and the SAS language

The step verbs a script is made of, their arguments, and the array
helpers.

### Step verbs

<!-- end list -->

  - `sas_data_step()` `sas_global()` `sas_deferred()` `sas_macro_let()`
    `sas_step_error()` `sas_macro_put()` `sas_macro_eval()`
    `sas_macro_evalf()` `sas_macro_symexist()` `sas_macro_symdel()` :
    Run one SAS step in a session
  - `sas_proc_datasets()` `sas_proc_append()` `sas_proc_delete()` : PROC
    DATASETS and other procedures as R calls
  - `sas_data_output()` : Write rows to an output data set of a DATA
    step
  - `sas_attrs()` `sas_char()` `sas_num()` : Variable attributes of the
    output data sets of a DATA step
  - `sas_macro_symputx()` `sas_macro_symput()` : CALL SYMPUTX and CALL
    SYMPUT in a DATA step

### Arguments of the step verbs

<!-- end list -->

  - `sas_dataset()` : A data set with data set options
  - `sas_vars()` `sas_expr()` : SAS syntax inside the R arguments of the
    step verbs
  - `sas_src()` : The SAS source of a step
  - `sas_var_spec()` `sas_input_spec()` : Variable descriptor of an
    INPUT statement

### Arrays and DO loops

<!-- end list -->

  - `sas_do_seq()` : The index values of an iterative DO

## Formats and informats

User formats defined by PROC FORMAT as factors or labelled vectors.

<!-- end list -->

  - `sas_fmt_factor()` : Formatted values as a factor
  - `sas_fmt_labelled()` : A VALUE format as value labels

## Procedures

A procedure on a data frame (a result object with its tables, output
data sets, listing and messages), its options and statements, and the
same call as a step in a session.

<!-- end list -->

  - `sas_proc_means()` `sas_proc_summary()` : PROC MEANS and PROC
    SUMMARY
  - `sas_means_options()` `sas_summary_options()` : Options of the PROC
    MEANS and PROC SUMMARY statement
  - `sas_proc_freq()` : PROC FREQ
  - `sas_freq_options()` : Options of the PROC FREQ statement
  - `sas_settings` : Settings of a procedure
  - `sas_proc_step()` : A PROC step in a session
  - `sas_proc_univariate()` : PROC UNIVARIATE
  - `sas_univariate_options()` : Options of the PROC UNIVARIATE
    statement
  - `sas_proc_compare()` : PROC COMPARE
  - `sas_compare_options()` : Options of the PROC COMPARE statement
  - `sas_proc_tabulate()` : PROC TABULATE
  - `sas_tabulate_options()` : Options of the PROC TABULATE statement
  - `sas_proc_contents()` : PROC CONTENTS
  - `sas_contents_options()` : Options of the PROC CONTENTS statement
  - `sas_proc_transpose()` : PROC TRANSPOSE
  - `sas_transpose_options()` : Options of the PROC TRANSPOSE statement
  - `sas_proc_rank()` : PROC RANK
  - `sas_rank_options()` : Options of the PROC RANK statement
  - `sas_proc_print()` : PROC PRINT
  - `sas_print_options()` : Options of the PROC PRINT statement
  - `sas_proc_copy()` `sas_copy_options()` : PROC COPY from R arguments
  - `sas_report_options()` `sas_proc_report()` : Options of the PROC
    REPORT statement
  - `sas_report_column()` `sas_report_define()` `sas_report_break()`
    `sas_report_rbreak()` `sas_report_line()` `sas_report_compute()` :
    Structured PROC REPORT statements
  - `sas_proc_format()` : PROC FORMAT
  - `sas_format_options()` : Options of the PROC FORMAT statement
  - `sas_proc_sql()` : PROC SQL
  - `sas_sql_options()` : Options of the PROC SQL statement
  - `sas_proc_sort()` : Sort a data set as PROC SORT does
  - `sas_means_output()` `sas_summary_output()` : The OUTPUT statement
    of PROC MEANS and SUMMARY as an R argument
  - `sas_univariate_output()` : The OUTPUT statement of PROC UNIVARIATE
    as an R argument
  - `sas_tabulate_table()` : The TABLE statement of PROC TABULATE
  - `sas_freq_tables()` : The TABLES statement of PROC FREQ
  - `sas_freq_exact()` : The EXACT statement of PROC FREQ

## ODS destinations

The listing, the HTML document and the ODS OUTPUT data sets, and the ODS
statements of a session.

<!-- end list -->

  - `sas_ods_listing()` : The output of the LISTING destination
  - `sas_ods_html()` : The output of the HTML destination
  - `sasonr_proc_result` : The output data sets and ODS tables of a
    procedure result
  - `sas_ods_open()` `sas_ods_close()` `sas_ods_output()`
    `sas_ods_proclabel()` : ODS statements in a script

## Log, results and IDE

The log of a run, the results page, and the IDE integration.

<!-- end list -->

  - `sas_log()` : The log of a result or a session
  - `sasonr_tidy_log()` : Show tidylog messages for an expression
  - `print(<sasonr_result>)` `print(<sasonr_proc_result>)` : Printing a
    result
  - `sas_results()` : The results page of a session
  - `sas_log_tab()` : The log of a session in an editor tab
  - `sas_markers()` : The ERROR and WARNING lines of a program in the
    Markers pane
  - `sas_connect()` `sas_disconnect()` : The libraries of a session in
    the Connections pane
  - `sas_view()` : View a data set with its formats and labels
  - `sas_run_job()` : Run a long SAS program in the background
  - `sasonr_addin_run_file()` `sasonr_addin_run_selection()` : Submit
    SAS code from the editor
  - `sasonr_addin_work()` : Add data frames to WORK from RStudio
  - `sasonr_ide` `sasonr.ide` `sasonr.results_page` `sasonr.log_tab`
    `sasonr.markers` `sasonr.connections` `sasonr.jobs`
    `sasonr.hyperlinks` : Using the panes of the IDE

## Front end (lexer, parser, analysis)

For developers.

<!-- end list -->

  - `sas_lex()` : Tokenize SAS source code
  - `sas_parse()` : Parse a SAS program
  - `sas_parse_expr()` : Parse a single SAS expression
  - `sas_analyze()` : Analyse a parsed DATA step

## Internal

Called by translated code; not for direct use. Names and arguments
change without notice.

<!-- end list -->

  - `mac_eval()` : Evaluate a macro expression

  - `ods_register()` : Register an ODS provider

  - `sas_log_view()` : The log view of an object (the S3 generic behind
    sas\_log())

  - `sas_mv_count()` : Count "missing values were generated" for one
    operation site

  - `sas_num_store()` :
    
    Value of a numeric variable after storage with `len` bytes (3-8)

  - `sas_rt_call_execute()` : CALL EXECUTE

  - `sas_rt_check_sorted()` : Stop with a SAS-style error when a data
    set is not sorted by the BY variables

  - `sas_rt_define_format()` : Register a user-defined format or
    informat in the run-time catalogue

  - `sas_rt_do_test()` : DO loop test for an iterative DO

  - `sas_rt_ds()` : Fetch a WORK data set and apply
    KEEP=/DROP=/RENAME=/FIRSTOBS=/OBS=

  - `sas_rt_dump_spec()` : Prepare the PDV dump of a step

  - `sas_rt_err_sync()` :
    
    Copy a pending data error into `_ERROR_` (and its NOTEs into the
    log)

  - `sas_rt_exist()` : EXIST runtime adapter

  - `sas_rt_file_write()` : Write the PUT output of a step to an
    external file (FILE statement)

  - `sas_rt_hash_call()` :
    
    Call a method of a hash object: the PDV after the call (the return
    code in `h$rc`, sas\_rt\_hash\_rc())

  - `sas_rt_hash_found_rc()` : The return code of FIND or CHECK for the
    rows of a look-up

  - `sas_rt_hash_lookup()` :
    
    Look the rows up in hash table `h`: the row of the table of each key
    (NA where it is not there)

  - `sas_rt_hash_new()` : Create a hash object (DECLARE HASH)

  - `sas_rt_hash_num_items()` : The number of entries of a hash object
    (NUM\_ITEMS)

  - `sas_rt_hash_rc()` : The return code of the last method call of a
    hash object

  - `sas_rt_hash_ready()` :
    
    Load hash table `h` (the DECLARE block of the first row) and return
    `df`

  - `sas_rt_hash_table()` : A hash object's table for vectorised
    look-ups (DECLARE HASH with DATASET:)

  - `sas_rt_hash_value()` :
    
    The value of data variable `var` after FIND: the table's value where
    the key was found, `prior` elsewhere (missing without it)

  - `sas_rt_hash_walk()` : The FIND / FIND\_NEXT walk over the items of
    each row's key (hash\_lookup.R walk\_form())

  - `sas_rt_hash_written()` :
    
    The data set a hash object's OUTPUT method wrote (`name`), as a
    tibble

  - `sas_rt_hiter_new()` :
    
    Create a hash iterator object (DECLARE HITER) over hash object `h`

  - `sas_rt_idx()` : Validate an array subscript and convert it to a
    1-based position

  - `sas_rt_idx_md()` :
    
    The element of a multi-dimensional array: subscripts `i` of
    dimensions with lower bounds `lo` and sizes `dims` (row-major)

  - `sas_rt_infile_open()` : Open an input stream

  - `sas_rt_input_at_end()` : Is the current record the last one?
    (INFILE END=)

  - `sas_rt_input_iter_end()` :
    
    End of a DATA step iteration: release a record held by a trailing
    `@`

  - `sas_rt_input_stmt()` : Execute one INPUT statement

  - `sas_rt_iter_begin()` :
    
    Begin an iteration: reset values, `_N_` and `_ERROR_`

  - `sas_rt_iter_dump()` :
    
    End-of-iteration PDV dump when `_ERROR_` is set

  - `sas_rt_iter_end()` : End an iteration

  - `sas_rt_lfold()` `sas_rt_rfold()` : Long chains of operations
    (translated code)

  - `sas_rt_lib_member()` : A member of a permanent library (LIBNAME) as
    a data frame

  - `sas_rt_lst_c()` : Append the listing of a procedure to the step's
    listing, keeping the centring units of both

  - `sas_rt_merge_input()` : The input table of a match-merge (MERGE +
    BY): one row per row of the plan

  - `sas_rt_merge_next()` :
    
    Execute a MERGE statement (`end`: its END= variable)

  - `sas_rt_merge_plan()` : Build the observation plan of a match-merge
    (MERGE + BY)

  - `sas_rt_merge_reader()` :
    
    A MERGE statement's reader: the match-merge plan of the data sets
    `dfs`

  - `sas_rt_mv_args()` : Arguments of a function call; missing numeric
    arguments are counted for the "Missing values were generated" NOTE
    at the call's position

  - `sas_rt_mv_res()` : Count missing results of a function call for the
    missing-value NOTE

  - `sas_rt_note_read()` : Record the observations read from an input
    data set (for the log NOTE)

  - `sas_rt_obs_window()` : Apply FIRSTOBS= / OBS= to a data frame
    (after WHERE)

  - `sas_rt_print_file()` : Write the PUT output of a step to the print
    file (FILE PRINT)

  - `sas_rt_print_n()` : Record the number of lines FILE PRINT wrote

  - `sas_rt_proc()` : Run a procedure of the PROC registry

  - `sas_rt_put_all()` :
    
    The lines of PUT *ALL*: every variable of the PDV as `name=value`,
    then `_ERROR_` and `_N_`, as in the error dump

  - `sas_rt_put_fvalue()` :
    
    Formatted PUT output (`put x 8.2;`): the field keeps its alignment
    blanks

  - `sas_rt_put_layout()` :
    
    PUT with column/line pointer controls (`@n`, `+n`, `/`)

  - `sas_rt_put_line()` : Assemble one PUT line per row

  - `sas_rt_put_new()` `sas_rt_put_keep()` `sas_rt_put_flush()` : PUT
    lines kept where the statement stands (L2)

  - `sas_rt_put_rows()` : Interleave several guarded PUT statements row
    by row (L1/L2)

  - `sas_rt_put_value()` : Text written by PUT for one value (list or
    named output)

  - `sas_rt_read_file()` : Read an external text file for INFILE (path
    relative to the working directory)

  - `sas_rt_read_input()` : Read all observations of a step whose only
    reader is one INPUT statement

  - `sas_rt_rows_to_tibble()` : Collect PDV rows written by OUTPUT into
    a tibble

  - `sas_rt_set_input()` : Combine the data sets of a SET statement
    (concatenate, or interleave with BY)

  - `sas_rt_set_next()` : Execute a SET (or UPDATE) statement: the next
    observation into the PDV (the step stops after the last one)

  - `sas_rt_set_point()` :
    
    Execute a SET statement with POINT=: observation `k` into the PDV

  - `sas_rt_set_reader()` :
    
    A SET statement's reader over the observations of `df`

  - `sas_rt_sort()` : Sort a data frame as PROC SORT does (run-time
    helper)

  - `sas_rt_sqlcase` : Runtime helper: PROC SQL CASE expression.

  - `sas_rt_sqlinlist` : Runtime helper: PROC SQL IN list.

  - `sas_rt_sqllike` : Runtime helper: PROC SQL LIKE operator.

  - `sas_rt_step_end()` : End a row-by-row step: the read NOTE counts of
    its readers

  - `sas_rt_step_loop()` : Run the loop of a row-by-row step

  - `sas_rt_step_output()` :
    
    The observations written to output data set `k`, as a tibble

  - `sas_rt_step_state()` : Start the state of a row-by-row DATA step

  - `sas_rt_stop_cut()` : The rows a vectorised step processes before a
    STOP statement

  - `sas_rt_store()` : Store PROC output data sets in WORK; returns
    their metadata

  - `sas_rt_sum_stmt()` : The sum statement of row-wise code: SUM(total,
    value), checked

  - `sas_rt_symdel()` : CALL SYMDEL

  - `sas_rt_symget()` : SYMGET runtime adapter

  - `sas_rt_symput()` : CALL SYMPUT / SYMPUTX

  - `sas_rt_titles_once()` : TITLE lines of a procedure's listing (none
    when the procedure writes no listing)

  - `sas_rt_trunc_chars()` : Truncate character columns to PDV lengths
    (later data sets of SET/MERGE)

  - `sas_rt_untranslated()` : Stop: a step that has no R translation

  - `sas_rt_update_at_end()` : The END= value of an UPDATE reader: its
    last observation was read

  - `sas_rt_update_reader()` : An UPDATE statement's reader: the
    observations of the step

  - `sas_rt_where_cond()` : Value of a WHERE condition

  - `sas_rt_write_pdv()` :
    
    Write the PDV to output data sets `k` (OUTPUT; all of them by
    default)

  - `sas_rt_zone()` `sas_rt_zop()` `sas_rt_zneg()` `sas_rt_zatom()` :
    Arithmetic evaluated as one unit (translated code)

  - `sas_sql_listing()` : PROC SQL report for a query result (as written
    to the listing)

  - `sas_rt_sum_acc()` : Internal helpers of the DATA step procedure
    form

  - `sasonr-runtime` `sas_rt_loop_unread` `sas_rt_put_named`
    `sas_rt_select_error` `sas_rt_stop_step` : Runtime helpers used by
    translated code

  - `sql_macro_finalize()` : Finalize a DuckDB SAS macro result in R

  - `sql_macro_registry()` : Registry of SAS scalar macros for DuckDB

  - `sql_macros_install()` : Install SAS scalar macros on a DuckDB
    connection
