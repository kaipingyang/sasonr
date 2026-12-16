# LEFT: each call is explained above it and followed by its result

# LEFT moves leading blanks to the end; trailing blanks are not shown, so the
# result reads 'abc'.
sas_fn_left("  abc") # left('  abc') = "abc"

# A string without leading blanks is unchanged.
sas_fn_left("abc") # left('abc') = "abc"

# A blank string stays blank.
sas_fn_left("   ") # left('   ') = ""

# LEFT keeps the length: the two leading blanks move to the end, so LENGTHC is
# still 4.
sas_fn_lengthc(sas_fn_left("  ab")) # lengthc(left('  ab')) = 4
