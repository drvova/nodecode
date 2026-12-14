# Fast paths added for performance must give the same results as the general code.
# % is C fmod (sign of the dividend), mod floors (sign of the divisor), mod by 0 is x.
(print (% -7 2) " " (% 7 -2) " " (% 7 2) " " (% 5.5 2))
(print (mod -7 2) " " (mod 7 -2) " " (mod 7 0) " " (mod -7.5 2))
(print (% 10 3 2) " " (mod 10 4 3) " " (% 4))
# peg (number): plain digit strings and the general scan-number path.
(def g (peg/compile '(some (* (number (some (+ :d (set "-.xe")))) (any " ")))))
(pp (peg/match g "0 007 42 123456789012345 1234567890123456 -12 1.5 1e3 0x10"))
# Named functions are traced only when the program refers to trace.
(defn sq [x] (* x x))
(print (sq 12))
