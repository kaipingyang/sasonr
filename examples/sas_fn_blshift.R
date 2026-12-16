# BLSHIFT: each call is explained above it and followed by its result

# Shifting 1 left by 4 bits multiplies it by 2 to the power 4, giving 16.
sas_fn_blshift(1, 4) # blshift(1, 4) = 16

# Shifting 3 (binary 11) left by one bit gives 6 (binary 110).
sas_fn_blshift(3, 1) # blshift(3, 1) = 6

# A missing argument gives a missing result.
sas_fn_blshift(NA_real_, 1) # blshift(., 1) = .
