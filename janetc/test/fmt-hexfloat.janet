# string/format %a and %A, as C printf's hex-float formatting.
# Negative zero is computed at run time: Chez 10 fasl files merge a -0.0 literal with 0.0.
(def fmts ["%a" "%A" "%.0a" "%#.0a" "%.1a" "%.3A" "%.20a" "%+a" "% a" "%20a" "%-20a|" "%020a" "%+015.2A" "%#a"])
(def vals [0 (/ -1 math/inf) 1 -1.5 0.1 255 1.96875 1.03125 1.09375 1.7976931348623157e308
           2.2250738585072014e-308 4.9406564584124654e-324 2.2250738585072009e-308 1e300
           -3.75e-5 math/inf (- math/inf) 123456789])
(each f fmts (each v vals (print (string/format f v))))
(print (string/format "%10a|%-10A|%010a" math/inf (- math/inf) math/nan))
