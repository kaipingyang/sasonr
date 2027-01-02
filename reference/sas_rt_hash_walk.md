# The FIND / FIND\_NEXT walk over the items of each row's key (hash\_lookup.R walk\_form())

Rows whose key has a j-th item run `body` (the loop's statements, a
function of the data of those rows) with the data variables of that
item, for j = 1, 2, ...: the rows in turn hold the values the loop
leaves after iteration j. Afterwards the data variables hold the last
item's values where the key has items (unchanged elsewhere) and `rc` is
the return code of the failed FIND or FIND\_NEXT. `cols`: the variables
the statements read or assign; `assigned`: those they assign.

## Usage

``` r
sas_rt_hash_walk(df, h, keys, rc, cols, assigned, body)
```
