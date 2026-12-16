# TRANSTRN: each call is explained above it and followed by its result

# TRANSTRN replaces every occurrence of the substring 'an' by 'AN'.
sas_fn_transtrn("banana", "an", "AN") # transtrn('banana', 'an', 'AN') = "bANANa"

# TRIMN('') is a zero-length string, so the target 'b' is removed entirely.
sas_fn_transtrn("abc", "b", sas_fn_trimn(" ")) # transtrn('abc', 'b', trimn('')) = "ac"

# The target does not occur, so the string is unchanged.
sas_fn_transtrn("abc", "x", "y") # transtrn('abc', 'x', 'y') = "abc"
