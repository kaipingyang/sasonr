# Create a hash object (DECLARE HASH)

`...`: the constructor arguments by tag (`dataset`, `ordered`,
`hashexp`, `multidata`); `.work`: WORK (for DATASET:); `.lengths`: the
lengths of the character variables of that data set; `.load`: with data
set options on DATASET:, a function that reads the data set with them
applied; `.vars`: its variables then; `.line`: the program line.

## Usage

``` r
sas_rt_hash_new(
  ...,
  .work = NULL,
  .lengths = NULL,
  .load = NULL,
  .vars = NULL,
  .line = NULL
)
```
