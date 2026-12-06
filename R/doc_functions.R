# Generated file: one roxygen block per SAS function -- do not edit by hand.

#' SAS `ABS(argument)`
#'
#' Absolute value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_abs.R
#' @family numeric functions
#' @name sas_f_abs
NULL

#' SAS `ANYALNUM(string <, start>)`
#'
#' Position of the first alphanumeric character (0 if none). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_anyalnum.R
#' @family character functions
#' @name sas_f_anyalnum
NULL

#' SAS `ANYALPHA(string <, start>)`
#'
#' Position of the first alphabetic character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_anyalpha.R
#' @family character functions
#' @name sas_f_anyalpha
NULL

#' SAS `ANYDIGIT(string <, start>)`
#'
#' Position of the first digit. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_anydigit.R
#' @family character functions
#' @name sas_f_anydigit
NULL

#' SAS `ANYLOWER(string <, start>)`
#'
#' Position of the first lowercase letter. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_anylower.R
#' @family character functions
#' @name sas_f_anylower
NULL

#' SAS `ANYPRINT(string <, start>)`
#'
#' Position of the first printable character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_anyprint.R
#' @family character functions
#' @name sas_f_anyprint
NULL

#' SAS `ANYPUNCT(string <, start>)`
#'
#' Position of the first punctuation character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_anypunct.R
#' @family character functions
#' @name sas_f_anypunct
NULL

#' SAS `ANYSPACE(string <, start>)`
#'
#' Position of the first white-space character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_anyspace.R
#' @family character functions
#' @name sas_f_anyspace
NULL

#' SAS `ANYUPPER(string <, start>)`
#'
#' Position of the first uppercase letter. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_anyupper.R
#' @family character functions
#' @name sas_f_anyupper
NULL

#' SAS `ARCOS(argument)`
#'
#' Arccosine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in from -1 to 1. Values outside the domain give a missing result with a note in the log; missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_arcos.R
#' @family numeric functions
#' @name sas_f_arcos
NULL

#' SAS `ARSIN(argument)`
#'
#' Arcsine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in from -1 to 1. Values outside the domain give a missing result with a note in the log; missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_arsin.R
#' @family numeric functions
#' @name sas_f_arsin
NULL

#' SAS `ATAN(argument)`
#'
#' Arctangent. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value (any real number). A missing value gives a missing result.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_atan.R
#' @family numeric functions
#' @name sas_f_atan
NULL

#' SAS `ATAN2(argument-1, argument-2)`
#'
#' Arctangent of the quotient of two arguments. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param y Numeric y coordinate (SAS argument-1). A missing value gives a missing result.
#' @param x Numeric x coordinate (SAS argument-2); the signs of `y` and `x` select the quadrant of the angle in (-pi, pi]. A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_atan2.R
#' @family numeric functions
#' @name sas_f_atan2
NULL

#' SAS `BAND(argument-1, argument-2)`
#'
#' Bitwise AND of two nonnegative integers. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param b Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example inst/examples/sas_f_band.R
#' @family special functions
#' @name sas_f_band
NULL

#' SAS `BETA(a, b)`
#'
#' Beta function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a First shape parameter, a positive number. Missing gives missing.
#' @param b Second shape parameter, a positive number. Missing gives missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_beta.R
#' @family numeric functions
#' @name sas_f_beta
NULL

#' SAS `BLSHIFT(argument-1, argument-2)`
#'
#' Bitwise left shift. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param n Number of bit positions to shift left, an integer from 0 to 31; bits shifted beyond bit 32 are lost.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example inst/examples/sas_f_blshift.R
#' @family special functions
#' @name sas_f_blshift
NULL

#' SAS `BNOT(argument)`
#'
#' Bitwise NOT. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing. All 32 bits are inverted.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example inst/examples/sas_f_bnot.R
#' @family special functions
#' @name sas_f_bnot
NULL

#' SAS `BOR(argument-1, argument-2)`
#'
#' Bitwise OR. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param b Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example inst/examples/sas_f_bor.R
#' @family special functions
#' @name sas_f_bor
NULL

#' SAS `BRSHIFT(argument-1, argument-2)`
#'
#' Bitwise right shift. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param n Number of bit positions to shift right, an integer from 0 to 31; zeros are shifted in from the left.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example inst/examples/sas_f_brshift.R
#' @family special functions
#' @name sas_f_brshift
NULL

#' SAS `BXOR(argument-1, argument-2)`
#'
#' Bitwise exclusive OR. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param b Numeric value treated as an unsigned 32-bit integer (0 to 4294967295); non-integers and values outside that range are invalid. Missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @example inst/examples/sas_f_bxor.R
#' @family special functions
#' @name sas_f_bxor
NULL

#' SAS `BYTE(n)`
#'
#' Character with the given byte code. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param n Integer code from 0 to 255 in the ASCII (Latin-1) collating sequence. A missing value gives a blank result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @example inst/examples/sas_f_byte.R
#' @family character functions
#' @name sas_f_byte
NULL

#' SAS `CAT(item-1 <, ..., item-n>)`
#'
#' Concatenates without removing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Character or numeric items to concatenate. Numeric items are converted with the BESTw. format and leading blanks are removed; a missing number becomes `.`. Character items are used as is, with all leading and trailing blanks kept.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @param .len Internal: length of the result buffer (the length of the target variable).
#' @param .self Internal: `TRUE` when the target variable is also one of the items.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_cat.R
#' @family character functions
#' @name sas_f_cat
NULL

#' SAS `CATS(item-1 <, ..., item-n>)`
#'
#' Concatenates after removing leading and trailing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Character or numeric items to concatenate. Numeric items are converted with the BESTw. format and leading blanks are removed; a missing number becomes `.`. Leading and trailing blanks are removed from every item.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @param .len Internal: length of the result buffer (the length of the target variable).
#' @param .self Internal: `TRUE` when the target variable is also one of the items.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_cats.R
#' @family character functions
#' @name sas_f_cats
NULL

#' SAS `CATT(item-1 <, ..., item-n>)`
#'
#' Concatenates after removing trailing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Character or numeric items to concatenate. Numeric items are converted with the BESTw. format and leading blanks are removed; a missing number becomes `.`. Trailing blanks are removed from every item; leading blanks are kept.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @param .len Internal: length of the result buffer (the length of the target variable).
#' @param .self Internal: `TRUE` when the target variable is also one of the items.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_catt.R
#' @family character functions
#' @name sas_f_catt
NULL

#' SAS `CATX(delimiter, item-1 <, ..., item-n>)`
#'
#' Strips items and joins the non-blank ones with a delimiter. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param sep Delimiter string inserted between consecutive nonblank items, used as given (its blanks are kept).
#' @param ... Character or numeric items to concatenate. Numeric items are converted with the BESTw. format and leading blanks are removed; a missing number becomes `.`. Leading and trailing blanks are removed from every item, and blank or missing items are skipped together with their delimiter.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @param .len Internal: length of the result buffer (the length of the target variable).
#' @param .self Internal: `TRUE` when the target variable is also one of the items.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_catx.R
#' @family character functions
#' @name sas_f_catx
NULL

#' SAS `CDF(distribution, quantile <, parameters>)`
#'
#' Cumulative distribution function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_cdf.R
#' @family probability functions
#' @name sas_f_cdf
NULL

#' SAS `CEIL(argument)`
#'
#' Smallest integer >= the argument, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. Fuzzed: a value within about 1E-12 of an integer is treated as that integer.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: A value within 1.5e-12 above an integer counts as that integer; a zero result is -0.
#' @example inst/examples/sas_f_ceil.R
#' @family numeric functions
#' @name sas_f_ceil
NULL

#' SAS `CEILZ(argument)`
#'
#' Smallest integer >= the argument, without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. No fuzzing is applied.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_ceilz.R
#' @family numeric functions
#' @name sas_f_ceilz
NULL

#' SAS `CHAR(string, position)`
#'
#' Single character at a position. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param pos Numeric position of the character to return. A position below 1, beyond the end of the string, or missing gives a blank result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_char.R
#' @family character functions
#' @name sas_f_char
NULL

#' SAS `CHOOSEC(index, value-1 <, ..., value-n>)`
#'
#' Character value selected by index. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Numeric index of the value to return. A negative index counts from the end of the list (-1 is the last); 0, missing, or an index beyond the list gives a blank result with a note in the log.
#' @param ... Character values to choose from.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_choosec.R
#' @family character functions
#' @name sas_f_choosec
NULL

#' SAS `CHOOSEN(index, value-1 <, ..., value-n>)`
#'
#' Numeric value selected by index. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Numeric index of the value to return. A negative index counts from the end of the list (-1 is the last); 0, missing, or an index beyond the list gives a missing result with a note in the log.
#' @param ... Numeric values to choose from.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_choosen.R
#' @family numeric functions
#' @name sas_f_choosen
NULL

#' SAS `CINV(p, df <, nc>)`
#'
#' Quantile of the chi-square distribution. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Numeric probability strictly between 0 and 1. A missing value gives a missing result.
#' @param df Degrees of freedom, a positive number (need not be an integer).
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_cinv.R
#' @family probability functions
#' @name sas_f_cinv
NULL

#' SAS `CMISS(argument-1 <, ..., argument-n>)`
#'
#' Number of missing arguments (numeric or character). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Numeric or character values. A numeric value counts as missing if it is `.` or a special missing value; a character value counts if it is blank.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_cmiss.R
#' @family descriptive functions
#' @name sas_f_cmiss
NULL

#' SAS `COALESCE(argument-1 <, ..., argument-n>)`
#'
#' First non-missing numeric argument. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Numeric values; the first one that is not `.` or a special missing value is returned. If all are missing the result is missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_coalesce.R
#' @family numeric functions
#' @name sas_f_coalesce
NULL

#' SAS `COALESCEC(argument-1 <, ..., argument-n>)`
#'
#' First non-blank character argument. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Character values; the first one that is not blank is returned. If all are blank the result is blank.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_coalescec.R
#' @family character functions
#' @name sas_f_coalescec
NULL

#' SAS `COLLATE(start-position <, end-position> | <, , length>)`
#'
#' String of characters in collating order. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param start Numeric code of the first character (0 to 255) in the ASCII collating sequence. Missing gives a blank result.
#' @param end Optional numeric code of the last character; when omitted the string runs to code 255 or for `len` characters.
#' @param len Optional length of the result, used only when `end` is omitted (written in SAS as the third argument after an empty second one). Default 200 characters at most.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @example inst/examples/sas_f_collate.R
#' @family character functions
#' @name sas_f_collate
NULL

#' SAS `COMB(n, r)`
#'
#' Number of combinations. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param n Total number of elements, a nonnegative integer. Missing gives missing.
#' @param r Number of chosen elements, an integer from 0 to `n`. Missing gives missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_comb.R
#' @family numeric functions
#' @name sas_f_comb
NULL

#' SAS `COMPARE(string-1, string-2 <, modifiers>)`
#'
#' Position of the first difference (signed). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a First character string (SAS string-1).
#' @param b Second character string (SAS string-2); the shorter string is padded with blanks.
#' @param mods Optional modifier string, default none. i ignores case; l removes leading blanks before comparing; n treats both strings as SAS name literals (quotes and n removed, case ignored); : truncates the longer string to the length of the shorter one.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_compare.R
#' @family character functions
#' @name sas_f_compare
NULL

#' SAS `COMPBL(source)`
#'
#' Compresses runs of blanks to one blank. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Each run of two or more blanks is replaced by one blank.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_compbl.R
#' @family character functions
#' @name sas_f_compbl
NULL

#' SAS `COMPRESS(source <, characters> <, modifiers>)`
#'
#' Removes characters from a string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param chars Optional character list; each character is removed (or kept with modifier k). When both `chars` and `mods` are omitted, blanks are removed.
#' @param mods Optional modifier string. k keeps the listed characters instead of removing them; i ignores case; t trims trailing blanks first; a adds letters, d digits, l lowercase letters, u uppercase letters, s whitespace, p punctuation, n letters, digits and underscore, f letters and underscore, x hexadecimal digits, c control characters, h horizontal tab to the list.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_compress.R
#' @family character functions
#' @name sas_f_compress
NULL

#' SAS `CONSTANT(constant <, parameter>)`
#'
#' Mathematical and machine constants. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param name Character name of the constant, not case sensitive: 'PI', 'E', 'EULER', 'BIG', 'LOGBIG', 'SQRTBIG', 'SMALL', 'LOGSMALL', 'SQRTSMALL', 'MACEPS', 'LOGMACEPS', 'SQRTMACEPS' or 'EXACTINT'.
#' @param p Optional numeric parameter, used only by 'EXACTINT': the number of bytes (integer from 3 to 8); without it 'EXACTINT' refers to 8 bytes.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_constant.R
#' @family numeric functions
#' @name sas_f_constant
NULL

#' SAS `COS(argument)`
#'
#' Cosine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in radians. A missing value gives a missing result.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_cos.R
#' @family numeric functions
#' @name sas_f_cos
NULL

#' SAS `COSH(argument)`
#'
#' Hyperbolic cosine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value (any real number). A missing value gives a missing result.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_cosh.R
#' @family numeric functions
#' @name sas_f_cosh
NULL

#' SAS `COUNT(string, substring <, modifiers>)`
#'
#' Number of occurrences of a substring. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param sub Character substring to count; occurrences do not overlap. A blank substring gives 0.
#' @param mods Optional modifier string, default none. i ignores case; t trims trailing blanks from `x` and `sub`.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_count.R
#' @family character functions
#' @name sas_f_count
NULL

#' SAS `COUNTC(string, characters <, modifiers>)`
#'
#' Number of occurrences of the listed characters. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param chars Character string; each character is a separate item of the list (order does not matter). Characters of `x` that appear in it are counted.
#' @param mods Optional modifier string. i ignores case; k or v counts characters NOT in the list; t trims trailing blanks; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the list.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_countc.R
#' @family character functions
#' @name sas_f_countc
NULL

#' SAS `COUNTW(string <, delimiters> <, modifiers>)`
#'
#' Number of words. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Words are counted in it.
#' @param dlm Optional character list of delimiters, each character a separate delimiter. Default: blank ! $ percent-sign & ( ) * + , - . / ; < ^ |.
#' @param mods Optional modifier string. m makes every delimiter separate words, so adjacent delimiters enclose an empty word; q ignores delimiters inside quoted substrings; b counts words from the end; i ignores case; k makes the delimiters all characters NOT listed; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the delimiters.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_countw.R
#' @family character functions
#' @name sas_f_countw
NULL

#' SAS `CSS(argument-1 <, ..., argument-n>)`
#'
#' Corrected sum of squares. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_css.R
#' @family descriptive functions
#' @name sas_f_css
NULL

#' SAS `CV(argument-1 <, ..., argument-n>)`
#'
#' Coefficient of variation. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Two or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if too few nonmissing values remain the result is missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_cv.R
#' @family descriptive functions
#' @name sas_f_cv
NULL

#' Runtime helper: Implicit character-to-numeric conversion of a function argument.
#'
#' Implicit character-to-numeric conversion of a function argument.
#'
#' @param x Character value used where a number is expected. Leading and trailing blanks are ignored; a value that is not a valid number gives a missing result with a note in the log.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example inst/examples/sas_f_cvt_c2n.R
#' @family internal functions
#' @keywords internal
#' @name sas_f_cvt_c2n
NULL

#' Runtime helper: Implicit numeric-to-character conversion of a function argument.
#'
#' Implicit numeric-to-character conversion of a function argument.
#'
#' @param x Numeric value used where a character value is expected; it is written with the BEST12. format, right-aligned in 12 columns, and a missing value becomes `.`.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example inst/examples/sas_f_cvt_n2c.R
#' @family internal functions
#' @keywords internal
#' @name sas_f_cvt_n2c
NULL

#' SAS `DATDIF(sdate, edate, basis)`
#'
#' Days between two dates under a day-count basis. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param start Starting SAS date value (SAS sdate). Missing gives missing.
#' @param end Ending SAS date value (SAS edate); before `start` gives a negative result. Missing gives missing.
#' @param basis Day-count basis: 'ACT/ACT' (or 'ACTUAL') counts actual days; '30/360' (or '360') counts 30-day months, treating the 31st as the 30th. Default 'ACT/ACT'.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_datdif.R
#' @family datetime functions
#' @name sas_f_datdif
NULL

#' SAS `DATE()`
#'
#' Current date. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_date.R
#' @family datetime functions
#' @name sas_f_date
NULL

#' SAS `DATEJUL(julian-date)`
#'
#' SAS date from a Julian date (yyddd or yyyyddd). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param j Julian date as a number yyddd or yyyyddd (year followed by the 3-digit day of the year); a 2-digit year is resolved with the YEARCUTOFF option. Missing gives missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_datejul.R
#' @family datetime functions
#' @name sas_f_datejul
NULL

#' SAS `DATEPART(datetime)`
#'
#' Date part of a datetime value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS datetime value (seconds since midnight, 1 January 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_datepart.R
#' @family datetime functions
#' @name sas_f_datepart
NULL

#' SAS `DATETIME()`
#'
#' Current datetime. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_datetime.R
#' @family datetime functions
#' @name sas_f_datetime
NULL

#' SAS `DAY(date)`
#'
#' Day of the month. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_day.R
#' @family datetime functions
#' @name sas_f_day
NULL

#' SAS `DEQUOTE(string)`
#'
#' Removes matching quotation marks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. If it starts with a quotation mark, the quoted part is returned with doubled quotes undoubled and the rest discarded; otherwise it is returned unchanged.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_dequote.R
#' @family character functions
#' @name sas_f_dequote
NULL

#' SAS `DHMS(date, hour, minute, second)`
#'
#' Datetime from date, hour, minute and second. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param d Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @param h Numeric hours; values above 23 carry over into later days. Missing gives missing.
#' @param m Numeric minutes; values above 59 carry over. Missing gives missing.
#' @param s Numeric seconds, fractions allowed. Missing gives missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_dhms.R
#' @family datetime functions
#' @name sas_f_dhms
NULL

#' SAS `DIVIDE(x, y)`
#'
#' Division that returns special missing values for division by zero. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric dividend (SAS x). Missing gives missing.
#' @param b Numeric divisor (SAS y). Division by 0 gives the special missing value .I for a positive dividend, .M for a negative one, and . for 0/0, without a log note.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_divide.R
#' @family numeric functions
#' @name sas_f_divide
NULL

#' SAS `EXIST(member-name <, member-type>)`
#'
#' Whether a SAS library member exists (1) or not (0). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param name Name.
#' @param type Argument `type` of the SAS function.
#' @param .work The WORK library to look in: an environment whose objects are the WORK data sets (for example `list2env(res$work)` for a result `res` of [sas_run()]; translated code passes the one of the running program). Without it a WORK member fails loud; SASHELP members are looked up in the SASHELP directory.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @family special functions
#' @name sas_f_exist
NULL

#' SAS `EXP(argument)`
#'
#' Exponential function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. Results that overflow give missing with a note in the log.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_exp.R
#' @family numeric functions
#' @name sas_f_exp
NULL

#' SAS `FACT(n)`
#'
#' Factorial. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param n Nonnegative integer. Missing gives missing; a result too large to represent gives missing with a note in the log.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_fact.R
#' @family numeric functions
#' @name sas_f_fact
NULL

#' SAS `FIND(string, substring <, modifiers> <, start>)`
#'
#' Position of a substring. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param sub Character substring to find. A zero-length substring gives 0.
#' @param a3 Either the modifiers (if character) or the start position (if numeric); the two may be given in either order. Modifiers: i ignores case; t trims trailing blanks from `string` and `substring`. Start: a positive value searches rightwards from that position, a negative value searches leftwards from position |start|, 0 gives 0; default 1.
#' @param a4 Either the modifiers (if character) or the start position (if numeric); the two may be given in either order. Modifiers: i ignores case; t trims trailing blanks from `string` and `substring`. Start: a positive value searches rightwards from that position, a negative value searches leftwards from position |start|, 0 gives 0; default 1.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_find.R
#' @family character functions
#' @name sas_f_find
NULL

#' SAS `FINDC(string <, characters> <, modifiers> <, start>)`
#'
#' Position of a character from a list. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param chars Character string; each character is a separate item of the list (order does not matter). Default blank (no characters, so only modifier classes are used).
#' @param a3 Either the modifiers (if character) or the start position (if numeric); the two may be given in either order. Modifiers: i ignores case; k (or v) searches for characters NOT in the list; b searches from right to left; t trims trailing blanks; o processes modifiers and characters only once; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the list. Start: a positive value searches rightwards from that position, a negative value searches leftwards from position |start|.
#' @param a4 Either the modifiers (if character) or the start position (if numeric); the two may be given in either order. Modifiers: i ignores case; k (or v) searches for characters NOT in the list; b searches from right to left; t trims trailing blanks; o processes modifiers and characters only once; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the list. Start: a positive value searches rightwards from that position, a negative value searches leftwards from position |start|.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_findc.R
#' @family character functions
#' @name sas_f_findc
NULL

#' SAS `FINDW(string, word <, delimiters> <, modifiers> <, start>)`
#'
#' Position (or number) of a word. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the string searched.
#' @param word Character word to find; leading and trailing blanks are ignored. It must be delimited on both sides by delimiters or the string ends.
#' @param dlm Optional delimiter characters. Default: blank ! $ percent-sign & ( ) * + , - . / ; < ^ |.
#' @param a4 Either the modifiers (if character) or the start position (if numeric). Modifiers: i ignores case; e returns the word number instead of the character position; t trims trailing blanks; a, d, l, u, s, p, n, f, x, c, h add the matching character classes to the delimiters; k makes the delimiters the characters NOT listed. Default blank (no modifiers). If numeric, it is the start position (see `a5`).
#' @param a5 Start position (numeric), used when `a4` holds modifiers. A positive value searches rightwards from that position; a negative value searches leftwards from position |start|. Default 1.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_findw.R
#' @family character functions
#' @name sas_f_findw
NULL

#' SAS `FINV(p, ndf, ddf <, nc>)`
#'
#' Quantile of the F distribution. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Numeric probability strictly between 0 and 1. A missing value gives a missing result.
#' @param n Numerator degrees of freedom (SAS ndf), a positive number.
#' @param d Denominator degrees of freedom (SAS ddf), a positive number.
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_finv.R
#' @family probability functions
#' @name sas_f_finv
NULL

#' SAS `FIRST(string)`
#'
#' First character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Its first character is returned, even if it is a blank.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_first.R
#' @family character functions
#' @name sas_f_first
NULL

#' SAS `FLOOR(argument)`
#'
#' Largest integer <= the argument, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. Fuzzed: a value within about 1E-12 of an integer is treated as that integer.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: A value within 1.5e-12 below an integer counts as that integer.
#' @example inst/examples/sas_f_floor.R
#' @family numeric functions
#' @name sas_f_floor
NULL

#' SAS `FLOORZ(argument)`
#'
#' Largest integer <= the argument, without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. No fuzzing is applied.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_floorz.R
#' @family numeric functions
#' @name sas_f_floorz
NULL

#' SAS `GAMMA(argument)`
#'
#' Gamma function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value; must not be 0 or a negative integer (poles), which give missing with a note in the log. Missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_gamma.R
#' @family numeric functions
#' @name sas_f_gamma
NULL

#' SAS `GCD(x-1 <, ..., x-n>)`
#'
#' Greatest common divisor. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Integer values. Any missing argument gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_gcd.R
#' @family numeric functions
#' @name sas_f_gcd
NULL

#' SAS `GEOMEAN(argument-1 <, ..., argument-n>)`
#'
#' Geometric mean. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_geomean.R
#' @family descriptive functions
#' @name sas_f_geomean
NULL

#' SAS `HARMEAN(argument-1 <, ..., argument-n>)`
#'
#' Harmonic mean. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_harmean.R
#' @family descriptive functions
#' @name sas_f_harmean
NULL

#' SAS `HMS(hour, minute, second)`
#'
#' Time value from hour, minute and second. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param h Numeric hours. Missing gives missing.
#' @param m Numeric minutes; values above 59 carry over. Missing gives missing.
#' @param s Numeric seconds, fractions allowed. Missing gives missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_hms.R
#' @family datetime functions
#' @name sas_f_hms
NULL

#' SAS `HOUR(time | datetime)`
#'
#' Hour. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS time value (seconds since midnight) or datetime value (seconds since 1 January 1960); only the time of day is used. A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_hour.R
#' @family datetime functions
#' @name sas_f_hour
NULL

#' SAS `IFC(condition, true, false <, missing>)`
#'
#' Character value chosen by a condition. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param cond Numeric condition: nonzero and nonmissing is true, 0 is false, missing selects `m`.
#' @param a Character value returned when the condition is true.
#' @param b Character value returned when the condition is false.
#' @param m Optional character value returned when the condition is missing; when omitted, `b` is returned.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_ifc.R
#' @family character functions
#' @name sas_f_ifc
NULL

#' SAS `IFN(condition, true, false <, missing>)`
#'
#' Numeric value chosen by a condition. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param cond Numeric condition: nonzero and nonmissing is true, 0 is false, missing selects `m`.
#' @param a Numeric value returned when the condition is true.
#' @param b Numeric value returned when the condition is false.
#' @param m Optional numeric value returned when the condition is missing; when omitted, `b` is returned.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_ifn.R
#' @family numeric functions
#' @name sas_f_ifn
NULL

#' SAS `INDEX(source, excerpt)`
#'
#' Position of a substring. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source searched.
#' @param s Character excerpt to find, including its trailing blanks. The result is the start position of the first occurrence, or 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_index.R
#' @family character functions
#' @name sas_f_index
NULL

#' SAS `INDEXC(source, excerpt-1 <, ..., excerpt-n>)`
#'
#' Position of the first character from a list. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source searched.
#' @param ... One or more character excerpts; each character of any excerpt is a search target. The search is case sensitive.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_indexc.R
#' @family character functions
#' @name sas_f_indexc
NULL

#' SAS `INDEXW(source, excerpt <, delimiters>)`
#'
#' Position of a word. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source searched.
#' @param word Character word to find; leading and trailing blanks are ignored. It must be delimited on both sides by delimiters or the string ends.
#' @param dlm Optional delimiter characters, default blank.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_indexw.R
#' @family character functions
#' @name sas_f_indexw
NULL

#' SAS `INPUT(source, <? | ??> informat.)`
#'
#' Reads a value with an informat. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param s Source value to read; a numeric source is first converted with BEST12.
#' @param fmt Parsed informat specification: a list with elements `name`, `w`, `d`, `char` and `text`, as produced by the translator from a informat written as `name w.d` (e.g. `8.3`, `z5.`, `$5.`). In SAS code this is the informat name itself, not a string.
#' @param qq Error-control modifier written before the informat: '' (default) writes a note and sets the error flag for invalid data; '?' suppresses the note; '??' suppresses the note and the error flag.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_input.R
#' @family special functions
#' @name sas_f_input
NULL

#' SAS `INPUTC(source, informat <, w>)`
#'
#' Reads a character value with an informat given at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param s Character source value to read.
#' @param fmt Character informat name given as a string, e.g. '$upcase3.'.
#' @param w Optional numeric width that overrides the informat width.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_inputc.R
#' @family special functions
#' @name sas_f_inputc
NULL

#' SAS `INPUTN(source, informat <, w <, d>>)`
#'
#' Reads a numeric value with an informat given at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param s Character source value to read.
#' @param fmt Numeric informat name given as a string, e.g. 'comma8.'.
#' @param w Optional numeric width that overrides the informat width.
#' @param d Optional number of decimal places that overrides the informat's.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_inputn.R
#' @family special functions
#' @name sas_f_inputn
NULL

#' SAS `INT(argument)`
#'
#' Integer part, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. Fuzzed: a value within about 1E-12 of an integer is treated as that integer.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: A value within 1.5e-12 of the next integer counts as that integer; `INT(0)` is -0.
#' @example inst/examples/sas_f_int.R
#' @family numeric functions
#' @name sas_f_int
NULL

#' SAS `INTCK(interval, start, end <, method>)`
#'
#' Number of interval boundaries between two dates. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param interval Character interval name such as 'DAY', 'WEEK', 'MONTH', 'QTR', 'YEAR', 'DTDAY', 'HOUR'; may include a multiplier and shift index (e.g. 'MONTH2.2').
#' @param from Starting date, time or datetime value (must match the interval type).
#' @param to Ending date, time or datetime value.
#' @param method Optional counting method: 'DISCRETE' (default, 'D') counts interval boundaries crossed; 'CONTINUOUS' ('C') counts complete intervals measured from `from`.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_intck.R
#' @family datetime functions
#' @name sas_f_intck
NULL

#' SAS `INTNX(interval, start, increment <, alignment>)`
#'
#' Date advanced by a number of intervals. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param interval Character interval name such as 'DAY', 'WEEK', 'MONTH', 'QTR', 'YEAR', 'DTDAY', 'HOUR'; may include a multiplier and shift index (e.g. 'MONTH2.2').
#' @param start Starting date, time or datetime value (must match the interval type).
#' @param n Integer number of intervals to move; negative moves backwards, 0 stays in the interval of `start`. Non-integers are truncated.
#' @param align Optional alignment of the result within the interval: 'BEGINNING' ('B', default), 'MIDDLE' ('M'), 'END' ('E') or 'SAME' ('S', same position as `start`).
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_intnx.R
#' @family datetime functions
#' @name sas_f_intnx
NULL

#' SAS `INTZ(argument)`
#'
#' Integer part, without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result. No fuzzing is applied.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_intz.R
#' @family numeric functions
#' @name sas_f_intz
NULL

#' SAS `JULDATE(date)`
#'
#' Julian date (yyddd) of a SAS date. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_juldate.R
#' @family datetime functions
#' @name sas_f_juldate
NULL

#' SAS `JULDATE7(date)`
#'
#' Seven-digit Julian date (yyyyddd). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_juldate7.R
#' @family datetime functions
#' @name sas_f_juldate7
NULL

#' SAS `KURTOSIS(argument-1, ..., argument-n)`
#'
#' Kurtosis. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Four or more numeric values. Missing values are ignored; with fewer than 4 nonmissing values or zero variance the result is missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_kurtosis.R
#' @family descriptive functions
#' @name sas_f_kurtosis
NULL

#' SAS `LARGEST(k, value-1 <, ..., value-n>)`
#'
#' k-th largest non-missing value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Positive integer rank: 1 returns the largest nonmissing value, 2 the second largest, and so on. If `k` exceeds the number of nonmissing values the result is missing.
#' @param ... Numeric values; missing values are ignored.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_largest.R
#' @family descriptive functions
#' @name sas_f_largest
NULL

#' SAS `LCM(x-1 <, ..., x-n>)`
#'
#' Least common multiple. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Integer values. Any missing argument gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_lcm.R
#' @family numeric functions
#' @name sas_f_lcm
NULL

#' SAS `LEFT(string)`
#'
#' Left-aligns a string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Leading blanks are moved to the end; the length is unchanged.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_left.R
#' @family character functions
#' @name sas_f_left
NULL

#' SAS `KLENGTH(string)`
#'
#' Number of characters up to the last non-blank character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result excludes trailing blanks; it is 0 for a blank string.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. `LENGTH()` counts bytes, `KLENGTH()` counts characters, as `nchar()` does. For a blank value `LENGTH()` returns 1 and `KLENGTH()` returns 0.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_klength.R
#' @family character functions
#' @name sas_f_klength
NULL

#' SAS `KSUBSTR(string, position <, length>)`
#'
#' Extracts a substring, counting positions and the length in characters. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. A value with bytes outside ASCII is not supported (fails loud): the length of a variable that takes its length from `KSUBSTR()` is not implemented for such values.
#' @param pos Starting character, an integer from 1 to the number of characters of `x`; a missing, smaller or larger position writes a note and sets the error flag.
#' @param len Optional number of characters; when omitted the rest of the string is returned. A length running past the end returns the rest of the string; a missing or nonpositive length is invalid (blank result).
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: An invalid position or length gives a blank result, sets `_ERROR_` and writes a NOTE (a nonpositive length also an ERROR); unlike `SUBSTR()`, a missing or nonpositive length does not return the rest, and a length past the end writes no NOTE. Arguments of magnitude between 32767 and 1E300, and lengths between 0 and 1, are not supported (fail loud). The result length is that of the source. `SUBSTR()` counts bytes, `KSUBSTR()` counts characters, as `substr()` does.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_ksubstr.R
#' @family character functions
#' @name sas_f_ksubstr
NULL

#' SAS `LENGTH(string)`
#'
#' Number of bytes up to the last non-blank character (1 for a blank string). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result excludes trailing blanks and is 1 for a blank string.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length. In a UTF-8 session the length counts bytes: a character outside ASCII takes two to four bytes, while `nchar()` counts it once.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_length.R
#' @family character functions
#' @name sas_f_length
NULL

#' SAS `LENGTHC(string)`
#'
#' Number of bytes including trailing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result includes trailing blanks.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length. In a UTF-8 session the length counts bytes: a character outside ASCII takes two to four bytes, while `nchar()` counts it once.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_lengthc.R
#' @family character functions
#' @name sas_f_lengthc
NULL

#' SAS `LENGTHM(string)`
#'
#' Bytes allocated for the string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result is the number of bytes allocated, including trailing blanks.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_lengthm.R
#' @family character functions
#' @name sas_f_lengthm
NULL

#' SAS `LENGTHN(string)`
#'
#' Number of bytes without trailing blanks (0 for a blank string). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The result excludes trailing blanks and is 0 for a blank string.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length. In a UTF-8 session the length counts bytes: a character outside ASCII takes two to four bytes, while `nchar()` counts it once.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_lengthn.R
#' @family character functions
#' @name sas_f_lengthn
NULL

#' SAS `LGAMMA(argument)`
#'
#' Natural logarithm of the gamma function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Positive numeric value. Missing gives missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_lgamma.R
#' @family numeric functions
#' @name sas_f_lgamma
NULL

#' SAS `LOG(argument)`
#'
#' Natural logarithm. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Positive numeric value. 0 or a negative value gives missing with a note in the log; missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_log.R
#' @family numeric functions
#' @name sas_f_log
NULL

#' SAS `LOG10(argument)`
#'
#' Base-10 logarithm. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Positive numeric value. 0 or a negative value gives missing with a note in the log; missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_log10.R
#' @family numeric functions
#' @name sas_f_log10
NULL

#' SAS `LOG2(argument)`
#'
#' Base-2 logarithm. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Positive numeric value. 0 or a negative value gives missing with a note in the log; missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_log2.R
#' @family numeric functions
#' @name sas_f_log2
NULL

#' SAS `LOGBETA(a, b)`
#'
#' Logarithm of the beta function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a First shape parameter, a positive number. Missing gives missing.
#' @param b Second shape parameter, a positive number. Missing gives missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_logbeta.R
#' @family numeric functions
#' @name sas_f_logbeta
NULL

#' SAS `LOGCDF(distribution, quantile <, parameters>)`
#'
#' Logarithm of the CDF. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_logcdf.R
#' @family probability functions
#' @name sas_f_logcdf
NULL

#' SAS `LOGPDF(distribution, quantile <, parameters>)`
#'
#' Logarithm of the density. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_logpdf.R
#' @family probability functions
#' @name sas_f_logpdf
NULL

#' SAS `LOGSDF(distribution, quantile <, parameters>)`
#'
#' Logarithm of the survival function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_logsdf.R
#' @family probability functions
#' @name sas_f_logsdf
NULL

#' SAS `LOWCASE(argument)`
#'
#' Converts to lowercase. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @section Letters outside ASCII: Letters outside ASCII get the upper or lower case of a UTF-8 session (e with acute accent becomes E with acute accent). In an R session that is not UTF-8, and for a letter whose other case has a different number of bytes, the function fails loud.
#' @example inst/examples/sas_f_lowcase.R
#' @family character functions
#' @name sas_f_lowcase
NULL

#' SAS `MAX(argument-1 <, ..., argument-n>)`
#'
#' Largest non-missing value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_max.R
#' @family descriptive functions
#' @name sas_f_max
NULL

#' SAS `MDY(month, day, year)`
#'
#' SAS date from month, day and year. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param m Month, an integer from 1 to 12.
#' @param d Day of the month, an integer valid for the month and year.
#' @param y Year with 2 or 4 digits; a 2-digit year is resolved with the YEARCUTOFF option. An invalid combination or a missing argument gives missing (with a note for invalid dates).
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_mdy.R
#' @family datetime functions
#' @name sas_f_mdy
NULL

#' SAS `MEAN(argument-1 <, ..., argument-n>)`
#'
#' Mean of the non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_mean.R
#' @family descriptive functions
#' @name sas_f_mean
NULL

#' SAS `MEDIAN(value-1 <, ..., value-n>)`
#'
#' Median of the non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_median.R
#' @family descriptive functions
#' @name sas_f_median
NULL

#' SAS `MIN(argument-1 <, ..., argument-n>)`
#'
#' Smallest non-missing value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_min.R
#' @family descriptive functions
#' @name sas_f_min
NULL

#' SAS `MINUTE(time | datetime)`
#'
#' Minute. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS time value (seconds since midnight) or datetime value (seconds since 1 January 1960); only the time of day is used. A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_minute.R
#' @family datetime functions
#' @name sas_f_minute
NULL

#' SAS `MISSING(numeric-expression | character-expression)`
#'
#' 1 if the value is missing (blank for character), else 0. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric or character value. A number is missing if it is `.` or a special missing value (`.A` to `.Z`, `._`); a character value is missing if it is blank.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Blank character values and special missing values (.A-.Z, ._) are missing; `is.na()` knows neither.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_missing.R
#' @family special functions
#' @name sas_f_missing
NULL

#' SAS `MOD(dividend, divisor)`
#'
#' Remainder, with fuzz; sign of the dividend. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric dividend; the remainder has its sign. Missing gives missing.
#' @param b Numeric divisor. 0 gives missing with a note in the log. The computation is fuzzed to correct for binary rounding.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_mod.R
#' @family numeric functions
#' @name sas_f_mod
NULL

#' SAS `MODZ(dividend, divisor)`
#'
#' Remainder without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param a Numeric dividend; the remainder has its sign. Missing gives missing.
#' @param b Numeric divisor. 0 gives missing with a note in the log. No fuzzing is applied.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_modz.R
#' @family numeric functions
#' @name sas_f_modz
NULL

#' SAS `MONTH(date)`
#'
#' Month. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_month.R
#' @family datetime functions
#' @name sas_f_month
NULL

#' SAS `N(argument-1 <, ..., argument-n>)`
#'
#' Number of non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Numeric values. `.` and special missing values are not counted.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_n.R
#' @family descriptive functions
#' @name sas_f_n
NULL

#' SAS `NMISS(argument-1 <, ..., argument-n>)`
#'
#' Number of missing numeric values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Numeric values. `.` and special missing values such as `.A` are counted as missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_nmiss.R
#' @family descriptive functions
#' @name sas_f_nmiss
NULL

#' SAS `NOTALNUM(string <, start>)`
#'
#' Position of the first non-alphanumeric character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_notalnum.R
#' @family character functions
#' @name sas_f_notalnum
NULL

#' SAS `NOTALPHA(string <, start>)`
#'
#' Position of the first non-alphabetic character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_notalpha.R
#' @family character functions
#' @name sas_f_notalpha
NULL

#' SAS `NOTDIGIT(string <, start>)`
#'
#' Position of the first non-digit. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_notdigit.R
#' @family character functions
#' @name sas_f_notdigit
NULL

#' SAS `NOTLOWER(string <, start>)`
#'
#' Position of the first character that is not lowercase. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_notlower.R
#' @family character functions
#' @name sas_f_notlower
NULL

#' SAS `NOTPRINT(string <, start>)`
#'
#' Position of the first character that is not printable. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_notprint.R
#' @family character functions
#' @name sas_f_notprint
NULL

#' SAS `NOTPUNCT(string <, start>)`
#'
#' Position of the first non-punctuation character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_notpunct.R
#' @family character functions
#' @name sas_f_notpunct
NULL

#' SAS `NOTSPACE(string <, start>)`
#'
#' Position of the first non-blank character. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_notspace.R
#' @family character functions
#' @name sas_f_notspace
NULL

#' SAS `NOTUPPER(string <, start>)`
#'
#' Position of the first character that is not uppercase. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to search. A numeric value is first converted to character with the BEST12. format.
#' @param start Optional numeric start position, default 1. A positive value searches rightwards from that position; a negative value searches leftwards (towards the beginning) from position |start|, starting at the end of the string if |start| exceeds the length. 0, or a positive start beyond the end of the string, gives 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_notupper.R
#' @family character functions
#' @name sas_f_notupper
NULL

#' SAS `NVALID(string <, validvarname>)`
#'
#' 1 if the string is a valid SAS variable name. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string to check as a SAS variable name; trailing blanks are ignored.
#' @param opt Optional naming rules: 'V7' (default) requires a letter or underscore first, then letters, digits or underscores, up to 32 characters; 'ANY' accepts any 1 to 32 characters; 'UPCASE' is V7 with uppercase letters only; 'NLITERAL' accepts V7 names and name literals such as 'my var'n.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_nvalid.R
#' @family special functions
#' @name sas_f_nvalid
NULL

#' SAS `ORDINAL(k, argument-1 <, ..., argument-n>)`
#'
#' k-th smallest value (missing values first). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Positive integer rank from 1 to the number of values; 1 returns the smallest.
#' @param ... Numeric values; missing values are kept and sort lowest, so they can be returned.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_ordinal.R
#' @family descriptive functions
#' @name sas_f_ordinal
NULL

#' SAS `PCTL(percentage, value-1 <, ..., value-n>)`
#'
#' Percentile (definition 5). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Percentage from 0 to 100 (percentile definition 5 of PROC UNIVARIATE). Outside that range or missing gives missing.
#' @param ... Numeric values; missing values are ignored.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_pctl.R
#' @family descriptive functions
#' @name sas_f_pctl
NULL

#' SAS `PDF(distribution, quantile <, parameters>)`
#'
#' Probability density (mass) function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_pdf.R
#' @family probability functions
#' @name sas_f_pdf
NULL

#' SAS `PERM(n <, r>)`
#'
#' Number of permutations. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param n Total number of elements, a nonnegative integer. Missing gives missing.
#' @param r Optional number of elements arranged, an integer from 0 to `n`; when omitted the result is n!.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_perm.R
#' @family numeric functions
#' @name sas_f_perm
NULL

#' SAS `POISSON(m, n)`
#'
#' Poisson cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param m Mean of the Poisson distribution, a nonnegative number.
#' @param n Count, a nonnegative integer; the result is P(X <= n).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_poisson.R
#' @family probability functions
#' @name sas_f_poisson
NULL

#' SAS `PROBBNML(p, n, m)`
#'
#' Binomial cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Success probability of each trial, from 0 to 1.
#' @param n Number of trials, a positive integer.
#' @param m Number of successes, an integer from 0 to `n`; the result is P(X <= m).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_probbnml.R
#' @family probability functions
#' @name sas_f_probbnml
NULL

#' SAS `PROBCHI(x, df <, nc>)`
#'
#' Chi-square cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value at which the chi-square CDF is evaluated. Missing gives missing.
#' @param df Degrees of freedom, a positive number.
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_probchi.R
#' @family probability functions
#' @name sas_f_probchi
NULL

#' SAS `PROBF(x, ndf, ddf <, nc>)`
#'
#' F cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value at which the F CDF is evaluated. Missing gives missing.
#' @param n Numerator degrees of freedom (SAS ndf), a positive number.
#' @param d Denominator degrees of freedom (SAS ddf), a positive number.
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_probf.R
#' @family probability functions
#' @name sas_f_probf
NULL

#' SAS `PROBIT(p)`
#'
#' Standard normal quantile. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Numeric probability strictly between 0 and 1. A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_probit.R
#' @family probability functions
#' @name sas_f_probit
NULL

#' SAS `PROBNORM(x)`
#'
#' Standard normal cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value at which the standard normal CDF is evaluated. Missing gives missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_probnorm.R
#' @family probability functions
#' @name sas_f_probnorm
NULL

#' SAS `PROBT(x, df <, nc>)`
#'
#' t cumulative probability. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value at which the t CDF is evaluated. Missing gives missing.
#' @param df Degrees of freedom, a positive number.
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_probt.R
#' @family probability functions
#' @name sas_f_probt
NULL

#' SAS `PROPCASE(argument <, delimiters>)`
#'
#' Converts to proper case. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. The first letter of each word is uppercased and all other letters lowercased.
#' @param dlm Optional characters that start a new word, replacing the default set: blank, slash, hyphen, open parenthesis, period and tab. Other characters do not start a word: `"o'brien"` gives `"O'brien"`, `"a.b,c;d"` gives `"A.B,c;d"`, and `"a(b"` gives `"A(B"` while `"a)b"` gives `"A)b"`.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @section Letters outside ASCII: Letters outside ASCII get the upper or lower case of a UTF-8 session (e with acute accent becomes E with acute accent). In an R session that is not UTF-8, and for a letter whose other case has a different number of bytes, the function fails loud.
#' @example inst/examples/sas_f_propcase.R
#' @family character functions
#' @name sas_f_propcase
NULL

#' SAS `PRXCHANGE(perl-regular-expression, times, source)`
#'
#' Substitutes with a Perl regular expression. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param re Pattern identifier from PRXPARSE or a Perl substitution string 's/pattern/replacement/' (capture groups referenced as $1, $2).
#' @param times Number of matches to replace; -1 replaces all matches.
#' @param x Character source string.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @param session A session from [sas_session()] that holds the PRXPARSE ids, for calls outside [sas_run()] (inside a run, the running session is used).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_prxchange.R
#' @family special functions
#' @name sas_f_prxchange
NULL

#' SAS `PRXMATCH(regular-expression-id | perl-regular-expression, source)`
#'
#' Position of the first match of a Perl regular expression. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param re Pattern identifier returned by PRXPARSE, or a Perl regular expression string in delimiters (e.g. '/b+/').
#' @param x Character source string to search; the result is the position of the first match, or 0.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @param session A session from [sas_session()] that holds the PRXPARSE ids, for calls outside [sas_run()] (inside a run, the running session is used).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_prxmatch.R
#' @family special functions
#' @name sas_f_prxmatch
NULL

#' SAS `PRXPARSE(perl-regular-expression)`
#'
#' Compiles a Perl regular expression. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param re Perl regular expression in delimiters, e.g. '/a+/i' or a substitution 's/a/b/'; options such as i follow the closing delimiter.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @param session A session from [sas_session()] that holds the PRXPARSE ids, for calls outside [sas_run()] (inside a run, the running session is used).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_prxparse.R
#' @family special functions
#' @name sas_f_prxparse
NULL

#' SAS `PUT(source, format.)`
#'
#' Writes a value with a format. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Value to format; numeric for numeric formats, character for character ($) formats.
#' @param fmt Parsed format specification: a list with elements `name`, `w`, `d`, `char` and `text`, as produced by the translator from a format written as `name w.d` (e.g. `8.3`, `z5.`, `$5.`). In SAS code this is the format name itself, not a string.
#' @param align Optional alignment written after the format: 'l' left-aligns (-L), 'r' right-aligns (-R), 'c' centers (-C) the formatted value within the width. Default none.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_put.R
#' @family special functions
#' @name sas_f_put
NULL

#' SAS `PUTC(source, format <, w>)`
#'
#' Writes a character value with a format given at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character value to format.
#' @param fmt Character format name given as a string, e.g. '$upcase3.'.
#' @param w Optional numeric width that overrides the format width.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Implements the SAS DATA step semantics (log NOTEs, `_ERROR_`), which base R has no counterpart for.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_putc.R
#' @family special functions
#' @name sas_f_putc
NULL

#' SAS `PUTN(source, format <, w <, d>>)`
#'
#' Writes a numeric value with a format given at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value to format.
#' @param fmt Numeric format name given as a string, e.g. 'comma10.'.
#' @param w Optional numeric width that overrides the format width.
#' @param d Optional number of decimal places that overrides the format's.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: w.d rounds the exact binary value half away from zero with a 1-ulp fuzz, writes -0.00 for negatives that round to zero and falls back to E notation when the value does not fit the width; `sprintf()` rounds half to even.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_putn.R
#' @family special functions
#' @name sas_f_putn
NULL

#' SAS `QTR(date)`
#'
#' Quarter of the year. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_qtr.R
#' @family datetime functions
#' @name sas_f_qtr
NULL

#' SAS `QUANTILE(distribution, probability <, parameters>)`
#'
#' Quantile function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric probability; strictly between 0 and 1 for continuous distributions, 0 to 1 inclusive for discrete ones. Missing gives missing.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_quantile.R
#' @family probability functions
#' @name sas_f_quantile
NULL

#' SAS `QUOTE(argument <, character>)`
#'
#' Adds quotation marks (trailing blanks kept). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Embedded quotation marks of the chosen kind are doubled.
#' @param q Optional quotation mark character, a double quote (default) or a single quote.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_quote.R
#' @family character functions
#' @name sas_f_quote
NULL

#' SAS `RANGE(argument-1 <, ..., argument-n>)`
#'
#' Range of the non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_range.R
#' @family descriptive functions
#' @name sas_f_range
NULL

#' SAS `RANK(x)`
#'
#' Position of a character in the collating sequence. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character value; the ASCII code (0 to 255) of its first character is returned.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_rank.R
#' @family character functions
#' @name sas_f_rank
NULL

#' SAS `REPEAT(argument, n)`
#'
#' Repeats a string n + 1 times. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param n Number of additional copies, a nonnegative integer; the result has n + 1 copies of `x`.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_repeat.R
#' @family character functions
#' @name sas_f_repeat
NULL

#' SAS `REVERSE(argument)`
#'
#' Reverses a string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Trailing blanks become leading blanks.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_reverse.R
#' @family character functions
#' @name sas_f_reverse
NULL

#' SAS `RIGHT(argument)`
#'
#' Right-aligns a string. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Trailing blanks are moved to the front; the length is unchanged.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_right.R
#' @family character functions
#' @name sas_f_right
NULL

#' SAS `ROUND(argument <, rounding-unit>)`
#'
#' Rounds half away from zero to a multiple of the unit, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @param unit Optional positive rounding unit, default 1; the result is the multiple of the unit nearest to `x`. Ties are rounded away from zero, with fuzzing to correct for binary representation.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Rounds half away from zero with a fuzz of about 1e-12 relative and returns the double nearest to the decimal multiple; `base::round()` rounds half to even on the binary value.
#' @example inst/examples/sas_f_round.R
#' @family numeric functions
#' @name sas_f_round
NULL

#' SAS `ROUNDE(argument <, rounding-unit>)`
#'
#' Rounds to a multiple of the unit, ties to even, with fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @param unit Optional positive rounding unit, default 1; the result is the multiple of the unit nearest to `x`. Exact ties are rounded to the even multiple.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Ties go to the even multiple as in `base::round()`, but with the same fuzz as ROUND, and the result is the decimal multiple.
#' @example inst/examples/sas_f_rounde.R
#' @family numeric functions
#' @name sas_f_rounde
NULL

#' SAS `ROUNDZ(argument <, rounding-unit>)`
#'
#' Rounds to a multiple of the unit, ties to even, without fuzz. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @param unit Optional positive rounding unit, default 1; the result is the multiple of the unit nearest to `x`. No fuzzing is applied, and exact ties are rounded to the even multiple.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: No fuzz; ties go to the even multiple; the result is the decimal multiple.
#' @example inst/examples/sas_f_roundz.R
#' @family numeric functions
#' @name sas_f_roundz
NULL

#' SAS `SCAN(string, count <, character-list <, modifiers>>)`
#'
#' The n-th word. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Words are extracted from it.
#' @param n Nonzero integer word number. A positive value counts words from the left, a negative value from the right (-1 is the last word); 0 or missing gives a blank result with a note in the log.
#' @param dlm Optional character list of delimiters, each character a separate delimiter. Default: blank ! $ percent-sign & ( ) * + , - . / ; < ^ |.
#' @param mods Optional modifier string. m makes every delimiter separate words, so adjacent delimiters enclose an empty word; q ignores delimiters inside quoted substrings; b counts words from the end; i ignores case; k makes the delimiters all characters NOT listed; a, d, l, u, s, p, n, f, x, c, h add letters, digits, lowercase, uppercase, whitespace, punctuation, name characters, name-start characters, hexadecimal digits, control characters or tabs to the delimiters.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_scan.R
#' @family character functions
#' @name sas_f_scan
NULL

#' SAS `SDF(distribution, quantile <, parameters>)`
#'
#' Survival function. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param dist Character name of the distribution, not case sensitive: 'NORMAL' (or 'GAUSS'), 'T', 'CHISQ', 'F', 'BINOMIAL', 'POISSON', 'UNIFORM', 'EXPONENTIAL', 'BETA', 'GAMMA' or 'LOGNORMAL'.
#' @param x Numeric value at which the function is evaluated (a count for discrete distributions). A missing value gives a missing result.
#' @param ... Distribution parameters in the order SAS 9.4 defines: NORMAL location and scale (default 0, 1); T df <, nc>; CHISQ df <, nc>; F ndf, ddf <, nc>; BINOMIAL p, n; POISSON mean; UNIFORM left, right (default 0, 1); EXPONENTIAL scale (default 1); BETA a, b; GAMMA shape <, scale>; LOGNORMAL location, scale (default 0, 1).
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_sdf.R
#' @family probability functions
#' @name sas_f_sdf
NULL

#' SAS `SECOND(time | datetime)`
#'
#' Second. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS time value (seconds since midnight) or datetime value (seconds since 1 January 1960); only the time of day is used. A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_second.R
#' @family datetime functions
#' @name sas_f_second
NULL

#' SAS `SIGN(argument)`
#'
#' Sign of the argument. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value. A missing value (`.` or a special missing value such as `.A`) gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_sign.R
#' @family numeric functions
#' @name sas_f_sign
NULL

#' SAS `SIN(argument)`
#'
#' Sine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in radians. A missing value gives a missing result.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_sin.R
#' @family numeric functions
#' @name sas_f_sin
NULL

#' SAS `SINH(argument)`
#'
#' Hyperbolic sine. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value (any real number). A missing value gives a missing result.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_sinh.R
#' @family numeric functions
#' @name sas_f_sinh
NULL

#' SAS `SKEWNESS(argument-1, argument-2, argument-3 <, ..., argument-n>)`
#'
#' Skewness. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Three or more numeric values. Missing values are ignored; with fewer than 3 nonmissing values or zero variance the result is missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_skewness.R
#' @family descriptive functions
#' @name sas_f_skewness
NULL

#' SAS `SMALLEST(k, value-1 <, ..., value-n>)`
#'
#' k-th smallest non-missing value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param k Positive integer rank: 1 returns the smallest nonmissing value, 2 the second smallest, and so on. If `k` exceeds the number of nonmissing values the result is missing.
#' @param ... Numeric values; missing values are ignored.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_smallest.R
#' @family descriptive functions
#' @name sas_f_smallest
NULL

#' Runtime helper: PROC SQL CASE expression.
#'
#' PROC SQL CASE expression.
#'
#' @param ... Alternating conditions and values of a PROC SQL CASE expression: when1, then1, when2, then2, ..., followed by the ELSE value, which is returned if no condition is true.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example inst/examples/sas_f_sqlcase.R
#' @family internal functions
#' @keywords internal
#' @name sas_f_sqlcase
NULL

#' Runtime helper: PROC SQL IN list.
#'
#' PROC SQL IN list.
#'
#' @param x Value tested by the IN operator; numeric or character.
#' @param ... List values; the result is 1 if `x` equals any of them (a missing value equals another missing value), else 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example inst/examples/sas_f_sqlinlist.R
#' @family internal functions
#' @keywords internal
#' @name sas_f_sqlinlist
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
#' @example inst/examples/sas_f_sqllike.R
#' @family internal functions
#' @keywords internal
#' @name sas_f_sqllike
NULL

#' Runtime helper: PROC SQL MONOTONIC().
#'
#' PROC SQL MONOTONIC().
#'
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @family internal functions
#' @keywords internal
#' @name sas_f_sqlmonotonic
NULL

#' Runtime helper: PROC SQL quantified comparison.
#'
#' PROC SQL quantified comparison.
#'
#' @param x Left-hand value of the comparison.
#' @param values Values returned by the subquery.
#' @param op Comparison operator as a string: '=', '^=', '<', '<=', '>' or '>='.
#' @param quant Quantifier: 'any' is true if the comparison holds for at least one value; 'all' if it holds for every value.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Used by translated code; not a SAS function.
#' @example inst/examples/sas_f_sqlquant.R
#' @family internal functions
#' @keywords internal
#' @name sas_f_sqlquant
NULL

#' SAS `SQRT(argument)`
#'
#' Square root. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Nonnegative numeric value. A negative value gives missing with a note in the log; missing gives missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_sqrt.R
#' @family numeric functions
#' @name sas_f_sqrt
NULL

#' SAS `STD(argument-1, argument-2 <, ..., argument-n>)`
#'
#' Standard deviation. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Two or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if too few nonmissing values remain the result is missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_std.R
#' @family descriptive functions
#' @name sas_f_std
NULL

#' SAS `STDERR(argument-1, argument-2 <, ..., argument-n>)`
#'
#' Standard error of the mean. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Two or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if too few nonmissing values remain the result is missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_stderr.R
#' @family descriptive functions
#' @name sas_f_stderr
NULL

#' SAS `STRIP(string)`
#'
#' Removes leading and trailing blanks. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Leading and trailing blanks are removed; an all-blank value gives a zero-length string.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_strip.R
#' @family character functions
#' @name sas_f_strip
NULL

#' SAS `SUBSTR(string, position <, length>)`
#'
#' Extracts a substring. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param pos Starting position, an integer from 1 to the length of `x`; a missing, smaller or larger position writes a note and sets the error flag. In a UTF-8 session positions count bytes: a character outside ASCII takes two to four positions.
#' @param len Optional number of bytes; when omitted the rest of the string is returned. A length running past the end returns the rest of the string; a missing or nonpositive length is invalid (blank result). A start or end inside a multi-byte character is not supported (fails loud).
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Invalid positions or lengths set `_ERROR_` and write a NOTE; the result length is that of the source. `SUBSTR()` counts bytes, `substr()` counts characters (see `KSUBSTR()`). SUBSTR on the left of `=` with a value that has bytes outside ASCII, and `%SYSFUNC(SUBSTR())` or PROC SQL calls with such a value, are not supported.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_substr.R
#' @family character functions
#' @name sas_f_substr
NULL

#' SAS `SUBSTRN(string, position <, length>)`
#'
#' Extracts a substring (zero-length results allowed). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @param pos Starting position; may be 0, negative or beyond the end, in which case only the part of the requested range inside the string is returned (no note).
#' @param len Optional number of characters; when omitted the rest of the string is returned. Lengths running past the end are cut without a note.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_substrn.R
#' @family character functions
#' @name sas_f_substrn
NULL

#' SAS `SUM(argument-1 <, ..., argument-n>)`
#'
#' Sum of the non-missing values. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_sum.R
#' @family descriptive functions
#' @name sas_f_sum
NULL

#' SAS `SYMGET(argument)`
#'
#' Value of a macro variable at run time. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param symtab Macro symbol table to look the variable up in (an environment or macro session supplied by the generated code; not part of the SAS syntax).
#' @param name Character name of the macro variable, not case sensitive; trailing blanks are ignored. A blank or invalid name gives a blank result with a note in the log.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Reads the macro symbol table of the running SAS program.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_symget.R
#' @family macro functions
#' @name sas_f_symget
NULL

#' SAS `TAN(argument)`
#'
#' Tangent. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value in radians. A missing value gives a missing result.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_tan.R
#' @family numeric functions
#' @name sas_f_tan
NULL

#' SAS `TANH(argument)`
#'
#' Hyperbolic tangent. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value (any real number). A missing value gives a missing result.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_tanh.R
#' @family numeric functions
#' @name sas_f_tanh
NULL

#' SAS `TIME()`
#'
#' Current time of day. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_time.R
#' @family datetime functions
#' @name sas_f_time
NULL

#' SAS `TIMEPART(datetime)`
#'
#' Time part of a datetime value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS datetime value (seconds since midnight, 1 January 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_timepart.R
#' @family datetime functions
#' @name sas_f_timepart
NULL

#' SAS `TINV(p, df <, nc>)`
#'
#' Quantile of the t distribution. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param p Numeric probability strictly between 0 and 1. A missing value gives a missing result.
#' @param df Degrees of freedom, a positive number (need not be an integer).
#' @param nc Optional noncentrality parameter, default 0 (central distribution); must be nonnegative.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Arguments and parameterisation are those of the SAS function (order of arguments, noncentrality), not those of R's d/p/q/r functions.
#' @example inst/examples/sas_f_tinv.R
#' @family probability functions
#' @name sas_f_tinv
NULL

#' SAS `TODAY()`
#'
#' Current date. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_today.R
#' @family datetime functions
#' @name sas_f_today
NULL

#' SAS `TRANSLATE(source, to-1, from-1 <, ..., to-n, from-n>)`
#'
#' Replaces characters. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source.
#' @param ... Pairs of character arguments to, from: each character of from is replaced by the character at the same position in to (blank if to is shorter). Several pairs may be given.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_translate.R
#' @family character functions
#' @name sas_f_translate
NULL

#' SAS `TRANSTRN(source, target, replacement)`
#'
#' Replaces substrings (zero-length allowed). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source.
#' @param from Character target substring; every occurrence is replaced.
#' @param to Replacement string; may be zero-length (e.g. `TRIMN('')`), which deletes the target.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_transtrn.R
#' @family character functions
#' @name sas_f_transtrn
NULL

#' SAS `TRANWRD(source, target, replacement)`
#'
#' Replaces substrings. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source.
#' @param from Character target substring; every occurrence is replaced.
#' @param to Replacement string. A blank literal is one blank, so the target cannot be deleted; use TRANSTRN with TRIMN for that.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_tranwrd.R
#' @family character functions
#' @name sas_f_tranwrd
NULL

#' SAS `TRIM(argument)`
#'
#' Removes trailing blanks (one blank for a blank string). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Trailing blanks are removed; an all-blank value gives one blank.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_trim.R
#' @family character functions
#' @name sas_f_trim
NULL

#' SAS `TRIMN(argument)`
#'
#' Removes trailing blanks (empty for a blank string). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. Trailing blanks are removed; an all-blank value gives a zero-length string.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_trimn.R
#' @family character functions
#' @name sas_f_trimn
NULL

#' SAS `UPCASE(argument)`
#'
#' Converts to uppercase. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @section Letters outside ASCII: Letters outside ASCII get the upper or lower case of a UTF-8 session (e with acute accent becomes E with acute accent). In an R session that is not UTF-8, and for a letter whose other case has a different number of bytes, the function fails loud.
#' @example inst/examples/sas_f_upcase.R
#' @family character functions
#' @name sas_f_upcase
NULL

#' SAS `USS(argument-1 <, ..., argument-n>)`
#'
#' Uncorrected sum of squares. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... One or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if all are missing the result is missing.
#' @param .at Internal: source position `c(line, column)` used in log NOTEs.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_uss.R
#' @family descriptive functions
#' @name sas_f_uss
NULL

#' SAS `VAR(argument-1, argument-2 <, ..., argument-n>)`
#'
#' Variance. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param ... Two or more numeric values (constants, variables or `OF` lists). Missing values, including special missing values, are ignored; if too few nonmissing values remain the result is missing.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments are ignored; the result is missing only when no argument is non-missing. R summary functions return NA unless `na.rm = TRUE`.
#' @example inst/examples/sas_f_var.R
#' @family descriptive functions
#' @name sas_f_var
NULL

#' SAS `VERIFY(source, excerpt-1 <, ..., excerpt-n>)`
#'
#' Position of the first character not in the excerpts. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character string. A numeric value is first converted to character with the BEST12. format. This is the source.
#' @param ... One or more character excerpts; the result is the position of the first character of `x` that is in none of them, or 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_verify.R
#' @family character functions
#' @name sas_f_verify
NULL

#' SAS `WEEK(<date <, descriptor>>)`
#'
#' Week number of the year. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Optional SAS date value; when omitted, today's date is used. Missing gives missing.
#' @param desc Optional descriptor (first letter used): 'U' (default) weeks start on Sunday, days before the first Sunday are week 0; 'V' ISO 8601 weeks starting on Monday, week 1 contains 4 January; 'W' weeks start on Monday, days before the first Monday are week 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_week.R
#' @family datetime functions
#' @name sas_f_week
NULL

#' SAS `WEEKDAY(date)`
#'
#' Day of the week (1 = Sunday). See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_weekday.R
#' @family datetime functions
#' @name sas_f_weekday
NULL

#' SAS `WHICHC(string, value-1 <, ..., value-n>)`
#'
#' Index of the first matching character value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Character value to look up; trailing blanks are ignored. A blank value is looked up like any other.
#' @param ... Character values; the result is the index of the first one equal to `x`, or 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS character values have a fixed length and are padded with blanks; trailing blanks do not count in comparisons. R strings have no fixed length.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_whichc.R
#' @family character functions
#' @name sas_f_whichc
NULL

#' SAS `WHICHN(argument, value-1 <, ..., value-n>)`
#'
#' Index of the first matching numeric value. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric value to look up. A missing value gives a missing result.
#' @param ... Numeric values; the result is the index of the first one equal to `x`, or 0.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: Missing arguments (including special missing values) give an ordinary missing value and are reported in the log; R propagates NA/NaN silently and has no special missing values.
#' @example inst/examples/sas_f_whichn.R
#' @family numeric functions
#' @name sas_f_whichn
NULL

#' SAS `YEAR(date)`
#'
#' Year. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param x Numeric SAS date value (days since 1 January 1960; negative values are dates before 1960). A missing value gives a missing result.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @example inst/examples/sas_f_year.R
#' @family datetime functions
#' @name sas_f_year
NULL

#' SAS `YRDIF(sdate, edate <, basis>)`
#'
#' Years between two dates under a day-count basis. See the [SAS documentation](https://documentation.sas.com/doc/en/lefunctionsref/9.4/titlepage.htm) (Functions and CALL Routines).
#'
#' @param start Starting SAS date value (SAS sdate). Missing gives missing.
#' @param end Ending SAS date value (SAS edate). Missing gives missing.
#' @param basis Optional basis: 'AGE' (default) gives the age in completed years plus a fraction; 'ACT/ACT' divides actual days in each calendar year by 365 or 366; '30/360' uses 30-day months and 360-day years; 'ACT/360' and 'ACT/365' divide actual days by 360 or 365.
#' @return A vector with one result per element (arguments are recycled), as the SAS function returns per observation.
#' @section Differences from R: SAS dates count days and SAS datetimes count seconds from 1960-01-01; R's Date and POSIXct start at 1970-01-01.
#' @section Character NA: A character `NA` counts as the blank value `" "`: SAS has no character missing value apart from blank, so `NA_character_` gives the result of a blank argument, element by element. A numeric `NA` is the numeric missing value. A logical `NA` (R's `NA`, an all-`NA` column) is the blank value in a character argument and the numeric missing value in a numeric one; in an argument that takes either type it gives the result both readings agree on, and fails loud where they differ.
#' @example inst/examples/sas_f_yrdif.R
#' @family datetime functions
#' @name sas_f_yrdif
NULL
