# An UPDATE statement's reader: the observations of the step

One DATA step iteration per transaction observation: the first one of a
BY group is applied to the group's first master observation, each later
one to the result of the one before; a BY group without transactions is
one iteration of its master observation, a BY group only in the
transaction data set starts from missing values. The implicit OUTPUT
writes only the last iteration of a BY group (`r$hold` is set on the
others); an OUTPUT statement writes every iteration. The group's other
master observations follow unchanged, one iteration each (`strict_dups`:
fail loud instead). A missing value in a transaction does not replace a
value (`missing = TRUE`: UPDATEMODE=NOMISSINGCHECK, it does); the
special missing values .A-.Z do; `._` is not supported. The FIRST. and
LAST. flags of the BY variables follow the iterations.

## Usage

``` r
sas_rt_update_reader(
  dfs,
  by,
  descending,
  missing = FALSE,
  strict_dups = FALSE,
  line = NULL
)
```
