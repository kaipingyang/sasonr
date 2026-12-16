# STRIP: each call is explained above it and followed by its result

# STRIP removes leading and trailing blanks.
sas_fn_strip("  a b  ") # strip('  a b  ') = "a b"

# A blank string stays blank.
sas_fn_strip(" ") # strip('') = ""

# A string without leading or trailing blanks is unchanged.
sas_fn_strip("abc") # strip('abc') = "abc"

# Stripping an all-blank string gives a zero-length result, so LENGTHC is 0.
sas_fn_lengthc(sas_fn_strip("   ")) # lengthc(strip('   ')) = 0
