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
  - `sas_symget()` : Read the value of a macro variable as text
  - `sas_symget_num()` : Read the value of a macro variable as numbers
  - `sas_export_work()` : Write WORK data sets as CSV files with an
    attribute table
  - `sasonr_strict` `sasonr.strict` `sasonr.precision` : Strict mode:
    approximate and unsupported features fail loud

## Steps and the SAS language

The step verbs a script is made of, their arguments, and the SAS
operators, values and control flow as R functions for your own R code.

### Step verbs

<!-- end list -->

  - `sas_data_step()` `sas_options()` `sas_title()` `sas_global()`
    `sas_deferred()` `sas_step_error()` `sas_macro_put()` : Run one SAS
    step in a session
  - `sas_proc_datasets()` `sas_proc_append()` `sas_proc_delete()` : PROC
    DATASETS and other procedures as R calls
  - `sas_data_output()` : Write rows to an output data set of a DATA
    step

### Arguments of the step verbs

<!-- end list -->

  - `sas_dataset()` : A data set with data set options
  - `sas_vars()` `sas_expr()` : SAS syntax inside the R arguments of the
    step verbs
  - `sas_src()` : The SAS source of a step

### Operators and values

<!-- end list -->

  - `sas_missing()` : SAS missing value
  - `sas_eq()` `sas_ne()` `sas_lt()` `sas_le()` `sas_gt()` `sas_ge()` :
    SAS comparison operators
  - `sas_in()` `sas_between()` : SAS IN and BETWEEN-AND operators
  - `sas_true()` `sas_not()` `sas_and()` `sas_or()` : SAS logical
    operators and truth values
  - `sas_add()` `sas_sub()` `sas_mul()` `sas_div()` `sas_pow()`
    `sas_neg()` : SAS arithmetic operators
  - `sas_concat()` `sas_max_op()` `sas_min_op()` : SAS concatenation,
    MIN and MAX operators
  - `sas_as_char()` : The value of a character variable of a given
    length

### IF-THEN/ELSE, BY groups, RETAIN and LAG

<!-- end list -->

  - `sas_if_else()` `sas_select()` : IF-THEN/ELSE and SELECT groups that
    run each branch only on its rows
  - `sas_first()` `sas_last()` : FIRST. and LAST. flags of BY groups
  - `sas_retain()` : A RETAIN variable carried forward over the rows
  - `sas_fn_lag()` `sas_fn_dif()` : LAG and DIF over a whole vector
  - `sas_cumsum()` : Running total of a sum statement

## SAS functions, formats and informats

One R function per SAS function; each page gives the SAS syntax and the
differences from base R.

### Character

<!-- end list -->

  - `sas_fn_anyalnum` :
    
    SAS `ANYALNUM(string <, start>)`

  - `sas_fn_anyalpha` :
    
    SAS `ANYALPHA(string <, start>)`

  - `sas_fn_anydigit` :
    
    SAS `ANYDIGIT(string <, start>)`

  - `sas_fn_anylower` :
    
    SAS `ANYLOWER(string <, start>)`

  - `sas_fn_anyprint` :
    
    SAS `ANYPRINT(string <, start>)`

  - `sas_fn_anypunct` :
    
    SAS `ANYPUNCT(string <, start>)`

  - `sas_fn_anyspace` :
    
    SAS `ANYSPACE(string <, start>)`

  - `sas_fn_anyupper` :
    
    SAS `ANYUPPER(string <, start>)`

  - `sas_fn_byte` :
    
    SAS `BYTE(n)`

  - `sas_fn_cat` :
    
    SAS `CAT(item-1 <, ..., item-n>)`

  - `sas_fn_cats` :
    
    SAS `CATS(item-1 <, ..., item-n>)`

  - `sas_fn_catt` :
    
    SAS `CATT(item-1 <, ..., item-n>)`

  - `sas_fn_catx` :
    
    SAS `CATX(delimiter, item-1 <, ..., item-n>)`

  - `sas_fn_char` :
    
    SAS `CHAR(string, position)`

  - `sas_fn_choosec` :
    
    SAS `CHOOSEC(index, value-1 <, ..., value-n>)`

  - `sas_fn_coalescec` :
    
    SAS `COALESCEC(argument-1 <, ..., argument-n>)`

  - `sas_fn_collate` :
    
    SAS `COLLATE(start-position <, end-position> | <, , length>)`

  - `sas_fn_compare` :
    
    SAS `COMPARE(string-1, string-2 <, modifiers>)`

  - `sas_fn_compbl` :
    
    SAS `COMPBL(source)`

  - `sas_fn_compress` :
    
    SAS `COMPRESS(source <, characters> <, modifiers>)`

  - `sas_fn_count` :
    
    SAS `COUNT(string, substring <, modifiers>)`

  - `sas_fn_countc` :
    
    SAS `COUNTC(string, characters <, modifiers>)`

  - `sas_fn_countw` :
    
    SAS `COUNTW(string <, delimiters> <, modifiers>)`

  - `sas_fn_dequote` :
    
    SAS `DEQUOTE(string)`

  - `sas_fn_find` :
    
    SAS `FIND(string, substring <, modifiers> <, start>)`

  - `sas_fn_findc` :
    
    SAS `FINDC(string <, characters> <, modifiers> <, start>)`

  - `sas_fn_findw` :
    
    SAS `FINDW(string, word <, delimiters> <, modifiers> <, start>)`

  - `sas_fn_first` :
    
    SAS `FIRST(string)`

  - `sas_fn_ifc` :
    
    SAS `IFC(condition, true, false <, missing>)`

  - `sas_fn_index` :
    
    SAS `INDEX(source, excerpt)`

  - `sas_fn_indexc` :
    
    SAS `INDEXC(source, excerpt-1 <, ..., excerpt-n>)`

  - `sas_fn_indexw` :
    
    SAS `INDEXW(source, excerpt <, delimiters>)`

  - `sas_fn_klength` :
    
    SAS `KLENGTH(string)`

  - `sas_fn_ksubstr` :
    
    SAS `KSUBSTR(string, position <, length>)`

  - `sas_fn_left` :
    
    SAS `LEFT(string)`

  - `sas_fn_length` :
    
    SAS `LENGTH(string)`

  - `sas_fn_lengthc` :
    
    SAS `LENGTHC(string)`

  - `sas_fn_lengthm` :
    
    SAS `LENGTHM(string)`

  - `sas_fn_lengthn` :
    
    SAS `LENGTHN(string)`

  - `sas_fn_lowcase` :
    
    SAS `LOWCASE(argument)`

  - `sas_fn_notalnum` :
    
    SAS `NOTALNUM(string <, start>)`

  - `sas_fn_notalpha` :
    
    SAS `NOTALPHA(string <, start>)`

  - `sas_fn_notdigit` :
    
    SAS `NOTDIGIT(string <, start>)`

  - `sas_fn_notlower` :
    
    SAS `NOTLOWER(string <, start>)`

  - `sas_fn_notprint` :
    
    SAS `NOTPRINT(string <, start>)`

  - `sas_fn_notpunct` :
    
    SAS `NOTPUNCT(string <, start>)`

  - `sas_fn_notspace` :
    
    SAS `NOTSPACE(string <, start>)`

  - `sas_fn_notupper` :
    
    SAS `NOTUPPER(string <, start>)`

  - `sas_fn_propcase` :
    
    SAS `PROPCASE(argument <, delimiters>)`

  - `sas_fn_quote` :
    
    SAS `QUOTE(argument <, character>)`

  - `sas_fn_rank` :
    
    SAS `RANK(x)`

  - `sas_fn_repeat` :
    
    SAS `REPEAT(argument, n)`

  - `sas_fn_reverse` :
    
    SAS `REVERSE(argument)`

  - `sas_fn_right` :
    
    SAS `RIGHT(argument)`

  - `sas_fn_scan` :
    
    SAS `SCAN(string, count <, character-list <, modifiers>>)`

  - `sas_fn_strip` :
    
    SAS `STRIP(string)`

  - `sas_fn_substr` :
    
    SAS `SUBSTR(string, position <, length>)`

  - `sas_fn_substrn` :
    
    SAS `SUBSTRN(string, position <, length>)`

  - `sas_fn_translate` :
    
    SAS `TRANSLATE(source, to-1, from-1 <, ..., to-n, from-n>)`

  - `sas_fn_transtrn` :
    
    SAS `TRANSTRN(source, target, replacement)`

  - `sas_fn_tranwrd` :
    
    SAS `TRANWRD(source, target, replacement)`

  - `sas_fn_trim` :
    
    SAS `TRIM(argument)`

  - `sas_fn_trimn` :
    
    SAS `TRIMN(argument)`

  - `sas_fn_upcase` :
    
    SAS `UPCASE(argument)`

  - `sas_fn_verify` :
    
    SAS `VERIFY(source, excerpt-1 <, ..., excerpt-n>)`

  - `sas_fn_whichc` :
    
    SAS `WHICHC(string, value-1 <, ..., value-n>)`

### Numeric, truncation and rounding

<!-- end list -->

  - `sas_fn_abs` :
    
    SAS `ABS(argument)`

  - `sas_fn_arcos` :
    
    SAS `ARCOS(argument)`

  - `sas_fn_arsin` :
    
    SAS `ARSIN(argument)`

  - `sas_fn_atan` :
    
    SAS `ATAN(argument)`

  - `sas_fn_atan2` :
    
    SAS `ATAN2(argument-1, argument-2)`

  - `sas_fn_beta` :
    
    SAS `BETA(a, b)`

  - `sas_fn_ceil` :
    
    SAS `CEIL(argument)`

  - `sas_fn_ceilz` :
    
    SAS `CEILZ(argument)`

  - `sas_fn_choosen` :
    
    SAS `CHOOSEN(index, value-1 <, ..., value-n>)`

  - `sas_fn_coalesce` :
    
    SAS `COALESCE(argument-1 <, ..., argument-n>)`

  - `sas_fn_comb` :
    
    SAS `COMB(n, r)`

  - `sas_fn_constant` :
    
    SAS `CONSTANT(constant <, parameter>)`

  - `sas_fn_cos` :
    
    SAS `COS(argument)`

  - `sas_fn_cosh` :
    
    SAS `COSH(argument)`

  - `sas_fn_divide` :
    
    SAS `DIVIDE(x, y)`

  - `sas_fn_exp` :
    
    SAS `EXP(argument)`

  - `sas_fn_fact` :
    
    SAS `FACT(n)`

  - `sas_fn_floor` :
    
    SAS `FLOOR(argument)`

  - `sas_fn_floorz` :
    
    SAS `FLOORZ(argument)`

  - `sas_fn_gamma` :
    
    SAS `GAMMA(argument)`

  - `sas_fn_gcd` :
    
    SAS `GCD(x-1 <, ..., x-n>)`

  - `sas_fn_ifn` :
    
    SAS `IFN(condition, true, false <, missing>)`

  - `sas_fn_int` :
    
    SAS `INT(argument)`

  - `sas_fn_intz` :
    
    SAS `INTZ(argument)`

  - `sas_fn_lcm` :
    
    SAS `LCM(x-1 <, ..., x-n>)`

  - `sas_fn_lgamma` :
    
    SAS `LGAMMA(argument)`

  - `sas_fn_log` :
    
    SAS `LOG(argument)`

  - `sas_fn_log10` :
    
    SAS `LOG10(argument)`

  - `sas_fn_log2` :
    
    SAS `LOG2(argument)`

  - `sas_fn_logbeta` :
    
    SAS `LOGBETA(a, b)`

  - `sas_fn_mod` :
    
    SAS `MOD(dividend, divisor)`

  - `sas_fn_modz` :
    
    SAS `MODZ(dividend, divisor)`

  - `sas_fn_perm` :
    
    SAS `PERM(n <, r>)`

  - `sas_fn_round` :
    
    SAS `ROUND(argument <, rounding-unit>)`

  - `sas_fn_rounde` :
    
    SAS `ROUNDE(argument <, rounding-unit>)`

  - `sas_fn_roundz` :
    
    SAS `ROUNDZ(argument <, rounding-unit>)`

  - `sas_fn_sign` :
    
    SAS `SIGN(argument)`

  - `sas_fn_sin` :
    
    SAS `SIN(argument)`

  - `sas_fn_sinh` :
    
    SAS `SINH(argument)`

  - `sas_fn_sqrt` :
    
    SAS `SQRT(argument)`

  - `sas_fn_tan` :
    
    SAS `TAN(argument)`

  - `sas_fn_tanh` :
    
    SAS `TANH(argument)`

  - `sas_fn_whichn` :
    
    SAS `WHICHN(argument, value-1 <, ..., value-n>)`

### Descriptive statistics

<!-- end list -->

  - `sas_fn_cmiss` :
    
    SAS `CMISS(argument-1 <, ..., argument-n>)`

  - `sas_fn_css` :
    
    SAS `CSS(argument-1 <, ..., argument-n>)`

  - `sas_fn_cv` :
    
    SAS `CV(argument-1 <, ..., argument-n>)`

  - `sas_fn_geomean` :
    
    SAS `GEOMEAN(argument-1 <, ..., argument-n>)`

  - `sas_fn_harmean` :
    
    SAS `HARMEAN(argument-1 <, ..., argument-n>)`

  - `sas_fn_kurtosis` :
    
    SAS `KURTOSIS(argument-1, ..., argument-n)`

  - `sas_fn_largest` :
    
    SAS `LARGEST(k, value-1 <, ..., value-n>)`

  - `sas_fn_max` :
    
    SAS `MAX(argument-1 <, ..., argument-n>)`

  - `sas_fn_mean` :
    
    SAS `MEAN(argument-1 <, ..., argument-n>)`

  - `sas_fn_median` :
    
    SAS `MEDIAN(value-1 <, ..., value-n>)`

  - `sas_fn_min` :
    
    SAS `MIN(argument-1 <, ..., argument-n>)`

  - `sas_fn_n` :
    
    SAS `N(argument-1 <, ..., argument-n>)`

  - `sas_fn_nmiss` :
    
    SAS `NMISS(argument-1 <, ..., argument-n>)`

  - `sas_fn_ordinal` :
    
    SAS `ORDINAL(k, argument-1 <, ..., argument-n>)`

  - `sas_fn_pctl` :
    
    SAS `PCTL(percentage, value-1 <, ..., value-n>)`

  - `sas_fn_range` :
    
    SAS `RANGE(argument-1 <, ..., argument-n>)`

  - `sas_fn_skewness` :
    
    SAS `SKEWNESS(argument-1, argument-2, argument-3 <, ...,
    argument-n>)`

  - `sas_fn_smallest` :
    
    SAS `SMALLEST(k, value-1 <, ..., value-n>)`

  - `sas_fn_std` :
    
    SAS `STD(argument-1, argument-2 <, ..., argument-n>)`

  - `sas_fn_stderr` :
    
    SAS `STDERR(argument-1, argument-2 <, ..., argument-n>)`

  - `sas_fn_sum` :
    
    SAS `SUM(argument-1 <, ..., argument-n>)`

  - `sas_fn_uss` :
    
    SAS `USS(argument-1 <, ..., argument-n>)`

  - `sas_fn_var` :
    
    SAS `VAR(argument-1, argument-2 <, ..., argument-n>)`

### Probability and distributions

<!-- end list -->

  - `sas_fn_cdf` :
    
    SAS `CDF(distribution, quantile <, parameters>)`

  - `sas_fn_cinv` :
    
    SAS `CINV(p, df <, nc>)`

  - `sas_fn_finv` :
    
    SAS `FINV(p, ndf, ddf <, nc>)`

  - `sas_fn_logcdf` :
    
    SAS `LOGCDF(distribution, quantile <, parameters>)`

  - `sas_fn_logpdf` :
    
    SAS `LOGPDF(distribution, quantile <, parameters>)`

  - `sas_fn_logsdf` :
    
    SAS `LOGSDF(distribution, quantile <, parameters>)`

  - `sas_fn_pdf` :
    
    SAS `PDF(distribution, quantile <, parameters>)`

  - `sas_fn_poisson` :
    
    SAS `POISSON(m, n)`

  - `sas_fn_probbnml` :
    
    SAS `PROBBNML(p, n, m)`

  - `sas_fn_probchi` :
    
    SAS `PROBCHI(x, df <, nc>)`

  - `sas_fn_probf` :
    
    SAS `PROBF(x, ndf, ddf <, nc>)`

  - `sas_fn_probit` :
    
    SAS `PROBIT(p)`

  - `sas_fn_probnorm` :
    
    SAS `PROBNORM(x)`

  - `sas_fn_probt` :
    
    SAS `PROBT(x, df <, nc>)`

  - `sas_fn_quantile` :
    
    SAS `QUANTILE(distribution, probability <, parameters>)`

  - `sas_fn_sdf` :
    
    SAS `SDF(distribution, quantile <, parameters>)`

  - `sas_fn_tinv` :
    
    SAS `TINV(p, df <, nc>)`

### Date and time

<!-- end list -->

  - `sas_fn_datdif` :
    
    SAS `DATDIF(sdate, edate, basis)`

  - `sas_fn_date` :
    
    SAS `DATE()`

  - `sas_fn_datejul` :
    
    SAS `DATEJUL(julian-date)`

  - `sas_fn_datepart` :
    
    SAS `DATEPART(datetime)`

  - `sas_fn_datetime` :
    
    SAS `DATETIME()`

  - `sas_fn_day` :
    
    SAS `DAY(date)`

  - `sas_fn_dhms` :
    
    SAS `DHMS(date, hour, minute, second)`

  - `sas_fn_hms` :
    
    SAS `HMS(hour, minute, second)`

  - `sas_fn_hour` :
    
    SAS `HOUR(time | datetime)`

  - `sas_fn_intck` :
    
    SAS `INTCK(interval, start, end <, method>)`

  - `sas_fn_intnx` :
    
    SAS `INTNX(interval, start, increment <, alignment>)`

  - `sas_fn_juldate` :
    
    SAS `JULDATE(date)`

  - `sas_fn_juldate7` :
    
    SAS `JULDATE7(date)`

  - `sas_fn_mdy` :
    
    SAS `MDY(month, day, year)`

  - `sas_fn_minute` :
    
    SAS `MINUTE(time | datetime)`

  - `sas_fn_month` :
    
    SAS `MONTH(date)`

  - `sas_fn_qtr` :
    
    SAS `QTR(date)`

  - `sas_fn_second` :
    
    SAS `SECOND(time | datetime)`

  - `sas_fn_time` :
    
    SAS `TIME()`

  - `sas_fn_timepart` :
    
    SAS `TIMEPART(datetime)`

  - `sas_fn_today` :
    
    SAS `TODAY()`

  - `sas_fn_week` :
    
    SAS `WEEK(<date <, descriptor>>)`

  - `sas_fn_weekday` :
    
    SAS `WEEKDAY(date)`

  - `sas_fn_year` :
    
    SAS `YEAR(date)`

  - `sas_fn_yrdif` :
    
    SAS `YRDIF(sdate, edate <, basis>)`

### Special (PRX, bitwise, MISSING)

<!-- end list -->

  - `sas_fn_band` :
    
    SAS `BAND(argument-1, argument-2)`

  - `sas_fn_blshift` :
    
    SAS `BLSHIFT(argument-1, argument-2)`

  - `sas_fn_bnot` :
    
    SAS `BNOT(argument)`

  - `sas_fn_bor` :
    
    SAS `BOR(argument-1, argument-2)`

  - `sas_fn_brshift` :
    
    SAS `BRSHIFT(argument-1, argument-2)`

  - `sas_fn_bxor` :
    
    SAS `BXOR(argument-1, argument-2)`

  - `sas_fn_missing` :
    
    SAS `MISSING(numeric-expression | character-expression)`

  - `sas_fn_nvalid` :
    
    SAS `NVALID(string <, validvarname>)`

  - `sas_fn_prxchange` :
    
    SAS `PRXCHANGE(perl-regular-expression, times, source)`

  - `sas_fn_prxmatch` :
    
    SAS `PRXMATCH(regular-expression-id | perl-regular-expression,
    source)`

  - `sas_fn_prxparse` :
    
    SAS `PRXPARSE(perl-regular-expression)`

### Macro variables and files

<!-- end list -->

  - `sas_fn_symget` :
    
    SAS `SYMGET(argument)`

  - `sas_fn_exist` :
    
    SAS `EXIST(member-name <, member-type>)`

### Formats and informats

<!-- end list -->

  - `sas_fn_put` :
    
    SAS `PUT(source, format.)`

  - `sas_fn_putc` :
    
    SAS `PUTC(source, format <, w>)`

  - `sas_fn_putn` :
    
    SAS `PUTN(source, format <, w <, d>>)`

  - `sas_fn_input` :
    
    SAS `INPUT(source, <? | ??> informat.)`

  - `sas_fn_inputc` :
    
    SAS `INPUTC(source, informat <, w>)`

  - `sas_fn_inputn` :
    
    SAS `INPUTN(source, informat <, w <, d>>)`

  - `sas_format_factor()` : Formatted values as a factor

  - `sas_format_labelled()` : A VALUE format as value labels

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
  - `sas_settings()` : Settings of a procedure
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
  - `sas_ods_output()` : The output data sets of a procedure result
  - `sas_ods_open()` `sas_ods_close()` `sas_ods_output_to()`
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

  - `sas_cmp()` : Three-way SAS comparison (missing sorts lowest)

  - `sas_feature_registry()` : Feature registry (functions, formats and
    informats) with the status of each feature

  - `sas_fmt_best()` : BESTw. format (right-aligned to width w)

  - `sas_fmt_text()` :
    
    Parse a format or informat name held in a string (`"date9."`,
    `"$char10."`)

  - `sas_format()` : Apply a SAS format to values

  - `sas_informat_read()` : Read text with an informat (one value)

  - `sas_log_view()` : The log view of an object (the S3 generic behind
    sas\_log())

  - `sas_miss_code()` : Rank of SAS missing values

  - `sas_mv_count()` : Count "missing values were generated" for one
    operation site

  - `sas_num_store()` :
    
    Value of a numeric variable after storage with `len` bytes (3-8)

  - `sas_parse_dt_literal()` : Convert a date/time/datetime literal body
    to its SAS numeric value

  - `sas_proc_stat_registry()` : PROC statistics registry

  - `sas_rt_and_sc()` `sas_rt_or_sc()` : AND / OR that evaluate the
    right operand only where needed

  - `sas_rt_arith()` `sas_rt_div()` `sas_rt_pow()` `sas_rt_neg()` :
    Arithmetic operators with their places (translated code)

  - `sas_rt_call_execute()` : CALL EXECUTE

  - `sas_rt_chain()` :
    
    Comparison chain `a < b < c`: every operand is evaluated once

  - `sas_rt_check_sorted()` : Stop with a SAS-style error when a data
    set is not sorted by the BY variables

  - `sas_rt_chr_arg()` : Check a character argument of a SAS function
    for bytes outside ASCII

  - `sas_rt_cumsum()` :
    
    Running total for a vectorised sum statement (`n + x;`)

  - `sas_rt_cvt_c2n` : Runtime helper: Implicit character-to-numeric
    conversion of a function argument.

  - `sas_rt_cvt_n2c` : Runtime helper: Implicit numeric-to-character
    conversion of a function argument.

  - `sas_rt_define_format()` : Register a user-defined format or
    informat in the run-time catalogue

  - `sas_rt_dif()` : DIF for row-wise code

  - `sas_rt_do_test()` : DO loop test for an iterative DO

  - `sas_rt_ds()` : Fetch a WORK data set and apply
    KEEP=/DROP=/RENAME=/FIRSTOBS=/OBS=

  - `sas_rt_dump_spec()` : Prepare the PDV dump of a step

  - `sas_rt_err_sync()` :
    
    Copy a pending data error into `_ERROR_` (and its NOTEs into the
    log)

  - `sas_rt_fcall()` : Call a SAS function with SAS's handling of
    missing and invalid arguments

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

  - `sas_rt_lag()` : LAG queue for row-wise (L3) code; one queue per
    call site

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

  - `sas_rt_num()` : Normalise an arithmetic result: special missing
    values and overflow (infinite results) become the ordinary missing
    value; each overflow is a data error ("A number has become too
    large").

  - `sas_rt_obs_window()` : Apply FIRSTOBS= / OBS= to a data frame
    (after WHERE)

  - `sas_rt_print_file()` : Write the PUT output of a step to the print
    file (FILE PRINT)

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

  - `sas_rt_recur_add()` :
    
    A retained running value over the rows: `t = t + e;`

  - `sas_rt_rows_to_tibble()` : Collect PDV rows written by OUTPUT into
    a tibble

  - `sas_rt_runs()` : Run numbers of a FIRST. flag (the groups of
    collapse::fcumsum())

  - `sas_rt_set_input()` : Combine the data sets of a SET statement
    (concatenate, or interleave with BY)

  - `sas_rt_set_next()` : Execute a SET (or UPDATE) statement: the next
    observation into the PDV (the step stops after the last one)

  - `sas_rt_set_point()` :
    
    Execute a SET statement with POINT=: observation `k` into the PDV

  - `sas_rt_set_reader()` :
    
    A SET statement's reader over the observations of `df`

  - `sas_rt_snap_new()` `sas_rt_snap()` `sas_rt_snap_rows()` : The rows
    written by the OUTPUT statements of a vectorised step

  - `sas_rt_sort()` : Sort a data frame as PROC SORT does (run-time
    helper)

  - `sas_rt_sort_values()` : CALL SORTN / SORTC: the values in ascending
    order (missing values first)

  - `sas_rt_sqlcase` : Runtime helper: PROC SQL CASE expression.

  - `sas_rt_sqlinlist` : Runtime helper: PROC SQL IN list.

  - `sas_rt_sqllike` : Runtime helper: PROC SQL LIKE operator.

  - `sas_rt_sqlmonotonic` : Runtime helper: PROC SQL MONOTONIC().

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

  - `sas_rt_sum_incr()` : Increments of a sum statement for
    collapse::fcumsum()

  - `sas_rt_sum_stmt()` : The sum statement of row-wise code: SUM(total,
    value), checked

  - `sas_rt_sum_total()` : The running total of a vectorised sum
    statement, checked

  - `sas_rt_symput()` : CALL SYMPUT / SYMPUTX

  - `sas_rt_tarr()` : A temporary array of constants as a look-up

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

  - `sas_symputx()` `sas_symput()` `sas_attrs()` `sas_char()`
    `sas_num()` `sas_rt_sum_acc()` : Stages of a DATA step in its
    procedure form

  - `sasonr-runtime` `sas_rt_loop_unread` `sas_rt_put_named`
    `sas_rt_select_error` `sas_rt_stop_step` `sas_rt_substr_assign` :
    Runtime helpers used by translated code

  - `sql_macro_finalize()` : Finalize a DuckDB SAS macro result in R

  - `sql_macro_registry()` : Registry of SAS scalar macros for DuckDB

  - `sql_macros_install()` : Install SAS scalar macros on a DuckDB
    connection
