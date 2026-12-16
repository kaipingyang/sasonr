# COMPRESS: each call is explained above it and followed by its result
# (dates are SAS day counts from 1960-01-01)

# With one argument COMPRESS removes all blanks.
sas_fn_compress("a b c") # compress('a b c') = "abc"

# The second argument lists the characters to remove: here '-'.
sas_fn_compress("a-b-c", "-") # compress('a-b-c','-') = "abc"

# The list '' is one blank and modifier 'd' adds the digits: blanks and digits
# are removed.
sas_fn_compress("a1 b2", "", "d") # compress('a1 b2','','d') = "ab"

# Modifier 'k' keeps instead of removing: the listed blank and the digits ('d')
# are kept.
sas_fn_compress("a1 b2", "", "kd") # compress('a1 b2','','kd') = "1 2"

# Modifier 'i' ignores case: removing 'a' also removes 'A'.
sas_fn_compress("ABC abc", "a", "i") # compress('ABC abc','a','i') = "BC bc"
