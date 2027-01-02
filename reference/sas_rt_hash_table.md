# A hash object's table for vectorised look-ups (DECLARE HASH with DATASET:)

`work`: WORK; `dataset`: the data set; `keys`, `data`: the key and data
variables; `types`: their PDV types (`"char"`, `"num"`), by name;
`lens`: the PDV lengths of the character ones; `ds_lens`: the lengths of
the character variables in the data set; `always`: the DECLARE runs
before the step's first read (the table is loaded also when the step
reads no row); `load`: with data set options on DATASET:, a function
that reads the data set with them applied (and writes its read NOTE);
`multi`: MULTIDATA: 'Y' (a walk visits every item of a key,
sas\_rt\_hash\_walk()). Loaded by sas\_rt\_hash\_ready().

## Usage

``` r
sas_rt_hash_table(
  work,
  dataset,
  keys,
  data,
  types,
  lens = NULL,
  ds_lens = NULL,
  always = FALSE,
  load = NULL,
  multi = FALSE,
  .line = NULL
)
```
