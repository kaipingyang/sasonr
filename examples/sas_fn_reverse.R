# REVERSE: each call is explained above it and followed by its result

# REVERSE reverses the order of the characters.
sas_fn_reverse("abc") # reverse('abc') = "cba"

# Trailing blanks become leading blanks.
sas_fn_reverse("abc  ") # reverse('abc  ') = "  cba"

# A blank string stays blank.
sas_fn_reverse(" ") # reverse('') = ""
