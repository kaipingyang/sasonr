# Load hash table `h` (the DECLARE block of the first row) and return `df`

`df`: the rows the step reads; a table whose DECLARE comes after the
read is not loaded when there is none. `first`: the column of the
iteration numbers, when the DECLARE stands after other statements (it
runs only when the first iteration reaches it).

## Usage

``` r
sas_rt_hash_ready(df, h, first = NULL)
```
