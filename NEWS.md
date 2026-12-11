# sasonr (development version)

### New features

* PROC RANK: `TIES=MEAN`, `LOW`, `HIGH` and `DENSE`, `DESCENDING`, `GROUPS=`,
  `FRACTION`, `PERCENT`, `NPLUS1` and `SAVAGE`, with the VAR, RANKS, BY,
  WHERE and LABEL statements. Missing values stay as they are. The R forms
  are `sas_proc_rank()` and `sas_rank_options()`, with the guide "PROC RANK".
  NORMAL= fails loud.

* Breaking: PROC SQL runs every query as DuckDB SQL written from the parsed
  statement (`sql_to_duck()`): FROM with data set options, joins, WHERE,
  GROUP BY and HAVING, summary functions and remerging, SELECT DISTINCT,
  ORDER BY, set operators and subqueries (scalar, IN, EXISTS, ANY and ALL,
  correlated or not). The relational code of PROC SQL in R is gone; there
  is no second path, so some queries that ran before now fail loud.
  - Rows come in the order of the PROC SQL plan: equality joins, merge
    joins, nested loops, and sorts whose rows of equal keys keep the order
    of PROC SQL's sort.
  - Chains of LEFT JOINs are merge joins, left deep in FROM order; an
    intermediate result is sorted again when the next key is another
    column. Inner joins of tables sorted by the key are merge joins in a
    chain too.
  - MEAN, STD, VAR, CSS, CV, STDERR, USS and MEDIAN are computed with the
    exact kernels of sasonr over the rows of each group in the order they
    are read; SUM in a correlated subquery is summed in that order in
    DuckDB.
  - PUT, INPUT, PUTN, PUTC, INPUTN and INPUTC apply their formats in R over
    the whole column at once; a function call whose arguments are all
    constants is evaluated once; more SAS functions have exact DuckDB forms
    (ROUND, SCAN, COMPRESS, FIND, PROPCASE, COUNTW, TRANWRD, CAT and
    others).
  - Truncated comparisons (EQT, GTT ...) pad a column to its length, and in
    join criteria compare the values without their trailing blanks.
  - MONOTONIC() works in the WHERE clause of a query of one table.
  - ANY and ALL with `<`, `<=`, `>` or `>=` compare with the lowest or
    highest value of the subquery, and the WHERE conditions of one table
    filter it before a join without keys, so neither builds a product of
    the tables.
  - Long expressions are written once as columns of their own, and AND/OR
    chains are balanced, so the SQL text grows linearly with the
    expression.
  - What has no DuckDB form fails loud with the SAS line:
    - MONOTONIC() in HAVING or in a query of more than one table;
    - a join whose right operand is a join;
    - the row order of an inner join of three tables or more, or of a
      comma join of three tables or more, without an ORDER BY that decides
      it (unless every input is sorted by the key);
    - AVG(), MEAN() and the other moments in a correlated subquery (SUM,
      COUNT, MIN and MAX work);
    - functions without an exact form over columns (PROBIT, YRDIF, INTCK,
      INTNX, EXIST, CAT functions with numeric column arguments);
    - a value that would write a message on a row (division by zero, an
      invalid argument);
    - a column whose length comes from the values of a query in FROM or of
      a subquery.

## sasonr 0.1.0.9031

* PROC SQL set operators (UNION, EXCEPT and INTERSECT, with and without ALL
  and CORR) and SELECT DISTINCT over a join decide their rows in DuckDB.
  A row that occurs c1 times in the first query and c2 times in the second
  occurs max(c1 - c2, 0) times in EXCEPT ALL and min(c1, c2) times in
  INTERSECT ALL; both give their rows sorted by every column. The output columns of every
  set operator, OUTER UNION [CORR] included, come from the columns of the
  two queries. EXCEPT ALL and INTERSECT ALL of rows that are equal but for
  0 and -0 now stop with an error saying this is not supported.

## sasonr 0.1.0.9030

Internal changes only.

## sasonr 0.1.0.9029

### New features

* PROC SQL gives rows of equal sort keys the order of its own sort (an
  in-place heapsort) for small and for large sorted data: ORDER BY, the
  rows of a remerged GROUP BY, and the tables of a LEFT JOIN. Between about
  100 KB and 400 KB of sorted rows that order is not known and the query
  fails loud as before. A remerged GROUP BY of a table sorted by the group
  columns keeps the order of the rows within a group, and an ORDER BY by the
  columns a remerged GROUP BY or a LEFT JOIN already sorted the rows by
  keeps their order.

* PROC SQL equality joins with duplicate keys have a known row order: an
  inner join reads the larger table row by row (for one of its rows, the
  first matching row comes first, the others in reverse order); a LEFT JOIN
  gives the rows by key, the rows of the right table as the outer loop. Two
  tables without equality keys join in a nested loop: an inner join loops
  over the table that reads fewer bytes, a LEFT or RIGHT JOIN over the table
  whose unmatched rows are dropped, with those rows appended after the loop.
  FULL joins without equality keys, joins without equality keys of a table
  the query reads no column from, chains of three tables or more and
  MONOTONIC() in a remerged group of three rows or more still fail loud.

* A summary query of no rows without GROUP BY gives MEDIAN 0, also when it
  remerges (one row, the other columns missing).

* PROC SORT accepts NOEQUALS for data of at most 100 KB: observations of
  equal BY values take the order of the sort. Larger data, and NOEQUALS
  with NODUPKEY, NODUPRECS, WHERE or data set options, fail loud.

* The PROC SQL option `_METHOD` is accepted. It does not change the results;
  the execution plan lines it adds to the log are not written.

## sasonr 0.1.0.9028

### Breaking changes

* PROC SQL queries without ORDER BY whose row order is not known now fail
  loud in every mode, also with `options(sasonr.strict = FALSE)`: a join
  without equality keys, a chain of three tables or more, an equality join
  outside the forms whose order sasonr knows, and a remerged group of three
  rows or more. Add ORDER BY to give the rows a defined order. Rows of equal
  ORDER BY keys still go through the strict gate.

* The option `sasonr.sql_duck` is removed. PROC SQL always runs its queries
  in DuckDB where it can; setting the option has no effect.

### New features

* PROC SQL runs queries over character columns with missing (`NA`) values or
  with UTF-8 text in DuckDB. `NA` is the blank value. UTF-8 values are
  compared, ordered and grouped by their bytes. A query with a character
  function, `||`, LIKE, a truncated comparison, CASE or CONTAINS applied to
  UTF-8 text is not run in DuckDB; it is evaluated in R as before, so the
  same checks apply. A WHERE part that gives a value with a byte below the
  blank (for example `'09'x`) is evaluated in R as before when the query only
  chooses rows; in a query that also sorts, removes duplicates, limits or
  computes items in DuckDB it still fails loud.

* PROC SQL runs the HAVING condition and the ORDER BY of a single-table
  grouped query in DuckDB when its summary functions are COUNT, N, FREQ,
  NMISS, MIN or MAX.

* In the WHERE clause of a single-table PROC SQL query, a part without a
  DuckDB form (PUT, INPUT, SCAN and other functions, and operations on UTF-8
  text) is evaluated in R over the rows of the table. DuckDB then filters
  the rows with it.

* PROC SQL sorts the rows of a single-table query with ORDER BY in DuckDB.

### Bug fixes

* PROC SQL `GROUP BY` of a name that is both a column of the table and a
  SELECT alias groups by the column in every query. A grouped query with a
  WHERE clause, data set options or `COUNT(DISTINCT ...)` grouped by the
  aliased item before.

## sasonr 0.1.0.9027

Internal changes only.

## sasonr 0.1.0.9026

Internal changes only.

## sasonr 0.1.0.9025

Internal changes only.

## sasonr 0.1.0.9024

### Performance

* PROC SQL `CREATE TABLE ... AS SELECT` statements of the shapes that run
  in DuckDB (a WHERE over one WORK table, equality joins of two tables,
  chains of inner and left joins) run there at every table size; small
  tables no longer take the R path. Results and the log are unchanged.

## sasonr 0.1.0.9023

### Performance

* A chain of PROC SQL `CREATE TABLE ... AS SELECT ... WHERE` statements,
  each selecting from the table before, tests each statement's own
  conditions only over the rows of the table it reads. A `sas_run()` call
  without a session reuses the DuckDB connection of the call before.

## sasonr 0.1.0.9022

### Performance

* PROC SQL `CREATE TABLE ... AS SELECT ... WHERE` statements run in one
  DuckDB query get back only the rows their conditions select, and a
  table selected from another one finds its rows there in one pass.
  Equality inner joins in DuckDB put their rows in order in R instead of
  sorting them in DuckDB. Results and the log are unchanged.

## sasonr 0.1.0.9021

### Performance

* Consecutive `CREATE TABLE ... AS SELECT ... WHERE` statements in one
  PROC SQL step run as one DuckDB query per source table. A table selected
  from another selected table is read from the original source with the
  conditions combined, so it is not registered again. Results, NOTEs and
  the log are unchanged; the statements run before anything that reads
  their results (a later step, a macro reference, an error, the end of the
  step).

## sasonr 0.1.0.9020

Internal changes only.

## sasonr 0.1.0.9019

### New features

* New option `sasonr.precision`: the numeric precision accepted for
  results (see `?sasonr_strict`). For now only the default `"E0"`, exact
  results, is accepted; other levels give an error.

## sasonr 0.1.0.9018

### Bug fixes

* A data frame passed to a run and replaced by a step no longer stays in
  memory until the run ends.

### Performance

* Programs with many steps run in time proportional to their number of
  steps: a step no longer copies or lists all of WORK. A program of many
  steps that each write a data set was slower with every step.

* PROC SQL chains of two inner or left equality joins of large WORK tables,
  and a WHERE clause after such a join (comparisons with constants, IN lists,
  AND, OR, NOT), run in DuckDB. Results are unchanged.

## sasonr 0.1.0.9017

### Performance

* PROC SQL joins and row selections build their result tables faster.

* Large data frames with character columns are read into a run and returned
  in its result faster.

## sasonr 0.1.0.9016

### Performance

* PROC SQL inner and left equality joins of large WORK tables run in DuckDB
  in more cases: the rows come out in their final order, the unmatched rows
  of a LEFT JOIN included. A left join whose row order does not depend on its
  keys no longer sorts its rows.

## sasonr 0.1.0.9015

### Performance

* Each step is parsed without scanning the program text before it, so the
  steps late in a long program start as fast as the early ones.

## sasonr 0.1.0.9014

### Performance

* PROC SQL `CREATE TABLE ... AS SELECT` of large WORK tables runs in DuckDB
  for a WHERE clause that compares columns of one table with constants and
  for equality joins (inner and left) of two tables. Results are unchanged;
  tables of fewer than 100,000 rows stay on the R path. Sessions share one
  in-memory DuckDB database, so starting a session stays fast.

## sasonr 0.1.0.9013

### Performance

* Row-by-row DATA steps that reset carried values in an IF-THEN DO block
  (`if first.usubjid then do; base = .; locf = .; end;`, as in baseline and
  LOCF derivations) now run over whole columns.

* Steps whose arithmetic meets many missing values run faster; the
  "Missing values were generated" NOTE is unchanged.

## sasonr 0.1.0.9012

### Breaking changes

* Breaking: `sas_proc_sql()` is now the procedure form of PROC SQL and takes
  no session: `sas_proc_sql(sql, tables = list(adsl = adsl), options =
  sas_sql_options(...))` runs the statements on data frames and returns a
  procedure result (as `sas_proc_means()` does): `sas_out()` gives the tables
  the statements created or changed, `sas_listing()` the reports of the
  SELECT statements, `sas_log()` the log, and the new `$macros` element the
  macro variables they set (`INTO :`, SQLOBS, SQLRC). An ERROR stops the call
  with an R error. In a session
  the step is `sas_proc_step(s, sas_proc_sql(sql))`; the session-first call
  `sas_proc_sql(s, sql)` is removed. `sas_script()` writes PROC SQL steps in
  this form; a step with a PROC SQL option that `sas_sql_options()` does not
  take keeps its SAS text in `sas_proc()`.

* Breaking: the PROC SQL and RESET options that sasonr accepted without
  their effect now fail loud: DOUBLE, FLOW, FEEDBACK, NOERRORSTOP, NOREMERGE,
  SORTMSG, NOWARNRECURS, LOOPS= and UNDO_POLICY=. The defaults (NODOUBLE,
  NOFLOW, NOFEEDBACK, ERRORSTOP, REMERGE, NOSORTMSG, WARNRECURS, EXEC) and
  STIMER, NOSTIMER, THREADS and NOTHREADS stay accepted.

### New features

* New `sas_sql_options()`: the options of the PROC SQL statement (NOPRINT,
  NUMBER, OUTOBS=, INOBS=, ...) as arguments. Procedure results have two new
  elements, `macros` and `plan` (reserved, `NULL`).

## sasonr 0.1.0.9011

### Performance

* PROC SQL correlated `EXISTS`, `IN` and scalar subqueries on one table that
  match enclosing rows by equal columns are computed once for all enclosing
  rows instead of once per row.

* Small programs run faster: the R code of a translated step is laid out
  only when it is shown (`$code`, `$translation`, `sas_script()`).

## sasonr 0.1.0.9010

### Bug fixes

* Functions, formats and informats:

  * `PRXPARSE()` numbers its pattern ids from 1 in each step; a constant
    pattern is compiled once, so every call of the same `PRXPARSE()`
    returns the same id (in a DO loop or on every observation).
  * `LENGTHM()` of `REPEAT()`, `CATS()`, `CATX()`, `TRANWRD()`, `QUOTE()`
    and `UPCASE(REPEAT())` is 32767; `PUT()` of `REPEAT()`, `CATS()`,
    `CATX()`, `TRANWRD()` or `UPCASE(REPEAT())` with a character format's
    default width uses that length. Other function results in these places
    fail loud.
  * `LGAMMA()` fails loud for arguments other than the integers up to 100,
    0.5 and the extremes.
  * E8601TM, IS8601TM, E8601DT and IS8601DT read a time with an hour above
    23, minutes above 59 or seconds of 60 or more as missing without an
    error. ANYDTTME and ANYDTDTM add such parts up (`10:61` is 11:01;
    with AM, PM or a sign they fail loud);
    ANYDTDTM rejects a value that ends with a period. B8601DA reads a year
    and a month (`202403`, `2024-03`) as the first day of the month.
    TRAILSGN rejects parentheses.
  * YYMMD7., MMYYS7. and similar formats write a four-digit year after 9999
    as asterisks (`****-01`); other widths fail loud for such years. E8601DN writes a special missing value as an
    ordinary one.

## sasonr 0.1.0.9009

### Performance

* `GCD`, `LCM`, `REVERSE`, `RANK`, `BYTE`, `WHICHN`, `WHICHC`, `CHOOSEN`,
  `CHOOSEC`, `GEOMEAN`, `HARMEAN` and `CATX` work on whole columns instead of
  row by row.

* `ANYALPHA()` and the other `ANY*` and `NOT*` functions, `COUNTC`, `FINDC`
  and `PROPCASE` are faster on ASCII text without missing values.

## sasonr 0.1.0.9008

### Bug fixes

* The `LAG` queue of a character argument starts with blanks of the
  argument's length, in row-by-row and vectorised steps alike.

### Performance

* DATA steps with `LAG` or `DIF` under IF conditions, and with a retained
  running total (`total = total + x;`, optionally reset at
  `FIRST.`), now run over whole columns.

* Comparisons and conditions in row-by-row steps are cheaper.

## sasonr 0.1.0.9007

### Bug fixes

* Very long expressions and deeply nested IF, DO and SELECT blocks no longer
  exhaust the R stack; nesting deeper than supported fails loud with an
  unsupported-feature error instead of an R error.

### Performance

* Parsing, analysis and translation take time proportional to the size of
  the program.

## sasonr 0.1.0.9006

Internal changes only.

## sasonr 0.1.0.9005

### Bug fixes

* PROC SQL `MEDIAN()` as a summary function averages the two middle values
  of an even count as `lo + (hi - lo) / 2` (the DATA step `MEDIAN()`
  function keeps `(lo + hi) / 2`). `MEDIAN()`, `NMISS()` and `SUMWGT()`
  with DISTINCT fail loud (DISTINCT was ignored).

* PROC SQL `MONOTONIC()` in a WHERE condition after other AND conditions
  counts only the rows that satisfied them. `MONOTONIC()` runs only in
  these forms: in a SELECT or CREATE TABLE ... AS SELECT query that reads
  one WORK table (no view, no data set options, no INOBS= or OUTOBS=, no
  CALCULATED), as a SELECT item of its own or `MAX(MONOTONIC())`, and as
  `MONOTONIC() <=`, `>`, `>=`, `IN` or `BETWEEN` values in a top-level AND
  condition of WHERE. Every other use fails loud, among them DELETE, UPDATE,
  INSERT, views, subqueries, set operations, joins, HAVING, GROUP BY, ORDER
  BY and nested expressions; so do a remerged query with a group of three
  rows or more, and a query without `MONOTONIC()` in its SELECT list after a
  query of the same step that called it after other WHERE conditions.

* PROC SQL fails loud (strict mode) for more results whose row order is not
  known: an outer join without equality keys, a remerged group of three rows
  or more of which HAVING keeps several rows, a query in FROM that remerges,
  and OUTER UNION or UNION ALL CORR of such results. With
  `options(sasonr.strict = FALSE)` a table whose ORDER BY keys leave
  different rows equal is flagged as unordered.

* PROC SQL ORDER BY (and GROUP BY without summary functions) no longer
  keeps the input order of rows with equal keys, which PROC SQL does not
  keep either. When such rows differ, the query fails loud, or with
  `options(sasonr.strict = FALSE)` runs with a warning that the row order
  may differ. Rows of equal keys that are equal rows, ORDER BY keys that
  make every row unique, and a table sorted by the ORDER BY keys (PROC
  SORT, or a PROC SQL table created with ORDER BY; same keys first, same
  directions) run as before. SELECT DISTINCT with ascending ORDER BY keys
  orders rows of equal keys by the selected columns.

## sasonr 0.1.0.9004

Internal changes only.

## sasonr 0.1.0.9003

### Bug fixes

* Listing layout:

  * PROC SQL equality joins without ORDER BY give their rows in a defined
    order. An inner join of two WORK data sets reads the larger one (rows
    times the width of the columns the query reads) row by row, each row with
    its match in the smaller one; LEFT, RIGHT and FULL joins give their rows
    by the key values, in the order of the ON conditions. Other equality
    joins without ORDER BY fail loud: a row matching several rows of the
    smaller table, outer joins with rows of equal keys or on expressions,
    joins of three tables, views, subqueries or data set options, and
    tables whose size is unclear under conditions or expressions of one
    table, or data sets with sort information. A number counts with its
    stored length. With ORDER BY a join runs when rows of equal ORDER BY
    keys are equal rows (also under a set operation or through a query in
    FROM). With `options(sasonr.strict = FALSE)` a join or remerge of
    unknown row order runs with a warning that the row order may differ.

## sasonr 0.1.0.9002

### Performance

* A function called on a long column with few distinct values (dates, visit
  names, subject IDs) computes each distinct combination of its arguments
  once. Values, NOTEs and `_ERROR_` are those of the call on every row: a
  call that would write a NOTE runs on every row as before.

* `ORDINAL()`, `INTNX()` and `INTCK()` on long vectors are faster: the
  invalid-argument NOTEs of many rows are written at once, and the alignment
  and method texts are read once per distinct value.

## sasonr 0.1.0.9001

### Breaking changes

* Breaking: a character `NA` given to a `sas_f_*()` function counts as the
  blank value `" "`, as SAS has no character missing value apart from blank.
  The function gives the result of a blank argument, element by element,
  instead of `NA` or an R error: `sas_f_upcase(NA_character_)` is `" "`,
  `sas_f_length(NA_character_)` is 1, `sas_f_missing(NA_character_)` is 1,
  `sas_f_index(NA_character_, "a")` is 0 and `sas_f_cats(c("a", NA), "b")` is
  `c("ab", "b")`. The value functions read it as the same blank value `" "`
  (they read it as `""` before): `sas_concat(NA_character_, "a")` is `" a"`,
  `sas_min_op(NA_character_, "a")` is `" "`; comparisons, `sas_in()` and
  `sas_between()` ignore trailing blanks, so they give the same results as
  before except colon comparisons (`sas_eq(NA_character_, "a", colon =
  TRUE)` is 0). A numeric `NA` stays the numeric missing
  value, and the empty string `""` stays a value of length zero.
  A logical `NA` (R's `NA`, an all-`NA` column read from a file) is read by
  the type of the argument: the blank value in a character argument
  (`sas_f_length(NA)` is 1, not `NA`), the numeric missing value in a
  numeric one. In an argument that takes either type it gives the result
  both readings agree on (`sas_f_missing(NA)` is 1) and fails loud where
  they differ (`CATS`, `LAG`) instead of giving `"NA"` or `NA`. The value of
  `PUT` is read by the format: blank under a character format, the numeric
  missing value otherwise.
  A character `NA` where a function takes a number is an error. `sas_f_lag()`
  of character values starts with the blank value `" "`, not `""`.

### New features

* Permanent libraries: `LIBNAME ref 'dir';` reads `.sas7bdat` members with
  their lengths, formats, informats, labels and data set label, and DATA
  steps, PROC output data sets and PROC SQL `CREATE TABLE` write members to
  the directory. PROC COPY copies data sets between libraries. Writing needs
  haven 2.6.0.9000 or later. Not supported yet: a data set label or a
  numeric length below 8 in a written member, `COMPRESS=`, indexed members,
  writing through the XPORT engine.

### Bug fixes

* Listing layout:

  * PROC PRINT centres a one-character heading over character values of
    uneven widths when the shortest value is at most 3 (a column 9 wide) or
    4 (12 wide) positions narrower than the widest.
  * PROC PRINT places headings over unformatted decimals by the widths
    of the values without the zero before the point (`0.10` counts 3
    wide), right-aligns them over a field with a sign position beside its
    widest values (`-1.50 0.25 12.00`), right-aligns a one-character heading
    over a column with a value `-0.5`, and centres a heading over a column of
    negative integers including the sign. Wider headings, more integer
    digits or decimals where these rules would move a heading fail loud, as
    do columns of values below 0.01 that need more decimals.
  * PROC SQL widens a column of numbers without a format to its name. A name
    longer than 12 with underscores is written on two lines; names where the
    place of the split is not clear fail loud. A character column under a
    label with blanks wraps the label one word a line.
  * PROC SQL and PROC PRINT pad text with a character U+0080 to U+009F by
    one column for it.
  * PROC SQL queries whose row order depends on how a join or a remerge
    loops (an inner join without equality keys, a remerged group of three
    rows or more, both without ORDER BY) fail loud, in reports, in CREATE
    TABLE and in INSERT.
  * PROC MEANS of a data set without observations writes no table and the
    NOTE "No observations in data set"; with CLASS, BY, OUTPUT, WHERE or
    NOPRINT it fails loud.

* PROC SQL `EQT`, `GTT` and the other truncated comparisons: in join criteria
  (columns of two tables) the values count without their trailing blanks; in
  a subsetting WHERE a column counts with its length and a literal as
  written. Other operands fail loud. A `NOT NULL` column constraint now fails
  loud like the other integrity constraints.

* A program passed as text marked LATIN1 keeps its bytes 0x80 to 0x9F as
  the characters U+0080 to U+009F (they were read as CP1252). Such a byte in
  the code (outside comments) of a program that changes case or tests
  character classes fails loud; pass text of another code page in UTF-8.

* PROC SQL `UNION`, `EXCEPT`, `INTERSECT`, `DISTINCT`, `GROUP BY` and
  equi-joins compare rows by their exact values. Two numbers that differ in
  the last bits (`0.1 + 0.2` and `0.3`) are no longer one row, rows whose
  character values contain the bytes 01x or 02x stay apart, and special
  missing values never equal a number near -1.7E308. `EXCEPT ALL` and
  `INTERSECT ALL` return their rows sorted.

* PROC SQL moment statistics (`SUM()`, `MEAN()`, `STD()` and the others) of
  groups whose rows have no defined order (`GROUP BY` on a data set not
  sorted by the group columns, a join, a view) are approximate: strict mode
  stops with `sasonr_strict_error` as before, and with
  `options(sasonr.strict = FALSE)` they are computed in the order of the
  rows.

* Character values that go on with a byte below the blank (01x to 1Fx) sort
  and compare as if the shorter value were padded with blanks: `'a' || '02'x`
  is less than `'a'`. This applies to comparisons, sorting (BY groups,
  `ORDER BY`, set operations, `DISTINCT`), CALL SORTC, the PROC SQL
  comparisons with `ANY` and `ALL` and the PROC SQL `MIN()` and `MAX()` of
  character values.

* A row-by-row step whose output data set keeps no variable (`KEEP=` of a
  variable the step does not have) now writes its observations, as a
  vectorised step does.

* PROC SQL resolves qualified column names as documented for table aliases:

  * A qualifier names the table with that correlation name: its alias, or
    the table name when the table has no alias. `from a, a as c where
    a.id = c.id` is a join of the two copies, not an ambiguous reference.
  * When no table has that correlation name, or that table lacks the
    column, the qualifier names the table with that real name at the same
    query level (`select a.x from a as t`). Two such tables give the ERROR
    "Column a.x was found in more than one table in the same scope."
  * A correlation name whose table lacks the column gives the ERROR "Column
    x could not be found in the table/view identified with the correlation
    name A." It no longer matches a column of an enclosing query.
  * Every ambiguous reference of a statement is reported before any join is
    built, so a large self-join with an ambiguous column fails at once.
    Columns that are not found are reported after them.

* Functions called with vectors give, row by row, what one call per row
  gives: `NVALID` and `WEEK` with a missing option in one row no longer
  stop with an R error; `CDF`, `SDF`, `PDF`, `QUANTILE`, `LOGCDF`,
  `LOGSDF` and `LOGPDF` use the distribution named in each row (not the
  first row's); `VERIFY` uses the characters of each row's set (not the
  characters of every row's set).

* `CAT`, `CATS`, `CATT` and `CATX` write each number in its own format: a
  number with decimals below 1E-5 no longer fails depending on the other
  rows of the column.

* `SUBSTRN` with an infinite position or length (possible only from R)
  fails with a message that says so.

* `sas_markers()`: the "may be incomplete" WARNING of a step stopped by an
  ERROR points to the first line of the step, not to the last line read.

* PROC PRINT: a numeric column under a user-defined format is as wide as
  its widest text (not the format's width, which `DEFAULT=` can make
  wider; a width given in the FORMAT statement is the least width), and
  texts of a nested numeric format or a picture keep their places in the
  column. Texts of uneven widths where only shorter ones start with blanks
  are not supported yet.

* A user-defined format with a width wider than its nested numeric format
  (`[best8.]` under a width of 10) writes the nested text on the left of
  the width, as it does at the nested format's own width.

* A DATA step stopped by an exception or by an execution-time ERROR keeps
  an output data set that existed before it, with the WARNING that it was
  not replaced.

* Corrected results for edge arguments of functions, informats and formats:

  * `CHAR(x, p)` is a blank when `p` itself is past the end (`CHAR('abc', 3.7)`).
  * `COMPRESS` with the T modifier trims the character list too.
  * `FIND`, `FINDC` and `FINDW` give a missing result for a missing start
    position in any argument position; `FINDC` uses the whole part of the
    start position; `FINDW` with E counts the words from the start position
    in the direction of the search (not a word cut by the start position),
    and with T trims the delimiter list.
  * `SCAN` with a word number of 2^31 or more is an invalid argument.
  * `WEEK` of a date before 1582 or of a huge value is a missing value.
  * Results of arithmetic, `SUM` and `MEAN` below the smallest normal number
    are 0 (of their sign), in every DATA step; a number below it read with
    the w.d informat is invalid data. A number below it read with HEX16. is
    kept, BESTw. writes it as 0, and adding 0 gives 0; other operations,
    functions and formats on such a number fail loud.
  * `MEAN` of two values whose sum overflows is an invalid argument (a
    missing result, its NOTEs and `_ERROR_`); with more values it fails loud,
    as does any function result that would be infinite without a NOTE.
  * ANYDTTME and ANYDTDTM read numbers separated by commas (`1,2,3`) as
    invalid data; other values with a comma fail loud.
  * The NOTE about numeric values converted to character gives the column of
    the sign of a negative constant (`COUNTW(-12.5, '.')`).
  * The COMMA, DOLLAR, COMMAX, DOLLARX and PERCENT informats remove dashes and
    right parentheses inside the field and read a left parenthesis as a minus
    sign; NLNUM reads like COMMA and takes a trailing minus sign; TRAILSGN
    does not remove dollar or percent signs.
  * The E8601TM, HHMMSS, TIME, ANYDTTME, ANYDTDTM and ANYDTDTE informats
    follow their documented field forms more closely (signs, AM/PM,
    separators, a year and quarter such as `20Q3`); `$QUOTE` keeps the
    leading blanks of a value that is not quoted.
  * Date formats write asterisks for dates before 1 January 1582 and from day
    6999999 on; a negative datetime half way between two shown values goes up.
  * Fail loud instead of giving a value that may differ: numbers with
    decimals and more than 12 digits in `CAT*` functions, `COUNTC` with K or V
    and a list of a blank and other characters, `SUBSTR` positions from 2^31,
    the byte 00 in a constant or a `$HEX` field, `HEX16.` infinity bit
    patterns, `WEEK` and day names of dates in 1582, dates after the year
    9999 in date formats, and `DATEw.` fields that continue with a time.

  The INPUT statement now reads numeric fields with the same code as the
  `INPUT` function.

* `WORDDATE5.` writes the abbreviated month name (`  Jan`); `WORDDATE` and
  `WORDDATX` in 12 and 14 columns write the abbreviated date even when the
  full one fits (`WORDDATX14.` of 0 is `1 Jan 1960`); `WORDDATX3.` writes the
  abbreviated month name. The other widths below 18 (13, 15 to 17, and the
  narrow widths not listed) fail loud.

* `PVALUE5.` writes 3 decimals (`<.001`, `0.500`): without `d`, `PVALUEw.`
  uses 4 decimals, 3 in five columns; below five columns the format is
  rejected in every call (`PUT`, `PUTN`, formats in procedures). An explicit
  `d` above `w - 2` fails loud.

* `Ew.d` ignores `d` and writes `w - 7` decimals (`E12.0` of 1234.5 is
  `1.23450E+03`); `E7.` of -1E308 is `-1E308`. `E7.` of other negative values
  with a three-digit exponent fails loud.

* `NEGPARENw.d` keeps all the decimals of the format or writes `BESTw.`
  (`NEGPAREN6.2` of 1234.5 is `1234.5`); very large values are written in E
  notation; a negative value that rounds to 0 is `0` in one column.
  `DOLLAR2.` of a negative value that rounds to 0 is `$0`. E notation keeps a
  decimal mantissa when three digits fit before its trailing zeros are
  dropped (`PERCENT10.2` of 939586291501115008 is `9.4E19%`). Whole numbers
  of 20 or more digits whose digits fit the width in `COMMA`, `DOLLAR`, `Z`
  and `PERCENT`, overflowing percentages and negative `DOLLAR` values that
  round to 0 in other widths without room for `$-0` fail loud.

* Time formats: `TIMEAMPMw.` rounds to whole seconds and shows the fields
  that fit the width (`TIMEAMPM7.` of 3599.5 is `1:00 AM`); `HHMMw.` and
  `MMSSw.` drop fields after rounding (`HHMM2.` of 86399.5 is `24`); `MMSSw.d`
  cuts the decimals that do not fit; `HOURw.1` drops the decimal when it does
  not fit. `TIMEAMPM.` of -0.5 is `12:00:00 PM`. Values of 1E15 seconds or
  more are asterisks. Values above 1E10, values too wide for `HHMM`, `MMSS`
  and `HOUR` in more than two columns, `TOD` values rounded to the next day,
  other negative `TIMEAMPM` values above -0.5 or half way between two seconds
  and values just below a half at the decimals shown fail loud.

### Performance

* Row-by-row DATA steps with many observations run faster. The printed
  code of a step does not change.

  * Expressions that depend only on the variables a SET statement reads
    (and on variables assigned once from such expressions) are computed
    once over the input columns, when that computation writes no NOTE and
    sets no `_ERROR_`. Otherwise they run per observation as before.
  * Input variables the loop no longer reads are not copied into the PDV
    for each observation.
  * Hash objects find and add entries in the same time however many
    entries they hold; an iterator sorts the keys once until they change.
  * The sum statement of two numbers is cheaper.

* Writing one number with a fixed number of decimals (w.d and the PROC
  tables that write values one at a time) is about 2.5 times faster.

* Long DATA steps run in time proportional to their length again: reading
  HEX16., HEXw. and E8601TM. values and the INTNX alignment and WEEKDAY
  checks no longer prepare an error for every call. A 432-line step with
  about 400 OUTPUT statements went from minutes to seconds.

* Large programs run in time proportional to their size in more places:
  steps with many BY variables, arrays, sum statements or IF/ELSE branches,
  long DATALINES, PROC SQL queries with many columns, PROC PRINT of many
  rows, macro `%DO` loops (also with MPRINT, MLOGIC and SYMBOLGEN) and many
  macro calls, wide data sets, and printing the R script of a deeply nested
  expression. A DATA step with 400 BY variables went from about five
  minutes to two seconds, a PROC SQL query with 2,000 columns from three
  minutes to six seconds. Each `sas_run()` also starts a few milliseconds
  faster.

## sasonr 0.1.0.9000

Internal changes only.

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
