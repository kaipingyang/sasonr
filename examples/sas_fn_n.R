# N: each call is explained above it and followed by its result

# N counts the nonmissing numeric arguments: 2.
sas_fn_n(1, NA_real_, 3) # n(1, ., 3) = 2

# All arguments are missing, so the count is 0.
sas_fn_n(NA_real_, NA_real_) # n(., .) = 0

# The special missing value .A is not counted.
sas_fn_n(sas_missing(".A"), 1) # n(.A, 1) = 1

# 0 is a nonmissing value, so it is counted.
sas_fn_n(0) # n(0) = 1
