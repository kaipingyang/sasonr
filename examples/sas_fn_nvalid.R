# NVALID: each call is explained above it and followed by its result

# NVALID returns 1 if the string is a valid SAS variable name; under the
# default V7 rules 'abc' is valid.
sas_fn_nvalid("abc") # nvalid('abc') = 1

# A V7 name cannot start with a digit, so the result is 0.
sas_fn_nvalid("1abc") # nvalid('1abc') = 0

# V7 names cannot contain blanks, so 'my var' is not valid.
sas_fn_nvalid("my var", "v7") # nvalid('my var', 'v7') = 0

# Option 'any' accepts any characters (1 to 32 bytes), including blanks.
sas_fn_nvalid("my var", "any") # nvalid('my var', 'any') = 1

# Option 'nliteral' accepts V7 names as well as name literals such as 'my
# var'n; '_x1' is a V7 name.
sas_fn_nvalid("_x1", "nliteral") # nvalid('_x1', 'nliteral') = 1
