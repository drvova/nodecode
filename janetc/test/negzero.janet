# Scanned negative zero keeps its sign (strtod.c), but an evaluated -0.0 literal is +0 because
# emit.c loads small integer-valued constants with LOAD_INTEGER; pp.c prints any zero as 0. NaN prints with its sign bit, as glibc's printf: C's NAN (math/nan)
# is "nan", and x86's default NaN from 0/0 is "-nan". macOS's libc prints any NaN as "nan" (negzero.expected.darwin).
(print -0.0)
(print (string/format "%f %g %.1e" -0.0 -0 -0x0))
(print (= 0 (/ 1 -0.0)) " " (/ 1 -0.0) " " (/ 1 -0) " " (/ 1 (scan-number "-0.0")))
(def z (scan-number "0"))
(print (/ 1 -1e-400))
(print math/nan " " (string/format "%f %G" math/nan math/nan))
(print (nan? (/ z z)) " " (/ z z) " " (string/format "%f" (/ z z)))
# The square root and logarithm of a negative number are that NaN too.
(print (math/sqrt -4) " " (math/log -1))
