# CATX: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# Join the items with the delimiter '-'.
sas_fn_catx("-", "a", "b", "c") # catx('-','a','b','c') = "a-b-c"

# Leading and trailing blanks of every item are removed before joining.
sas_fn_catx("-", "  a ", "b  ", " c") # catx('-','  a ','b  ',' c') = "a-b-c"

# A blank item is skipped (no doubled delimiter).
sas_fn_catx("-", "a", " ", "c") # catx('-','a',' ','c') = "a-c"

# A numeric missing item is not skipped: it is written as '.'.
sas_fn_catx("-", "a", NA_real_, "c") # catx('-','a',.,'c') = "a-.-c"
