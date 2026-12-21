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
# n-ary + - * and unary - fold through inline binary fixnum steps.
(defn nary-g [a b c] (print (+ a b c) " " (- a b c) " " (* a b c) " " (- a) " " (+ a b c a) " " (* a b c a)))
(nary-g 1 2 3) (nary-g 0 0 -1) (nary-g 4503599627370496 4503599627370496 1) (nary-g 9007199254740992 1 1) (nary-g 1.5 2 -0.0)
(nary-g 3037000499 3037000499 3037000499) (nary-g -9007199254740992 -1 -1)
(def NT @{:+ (fn [x y] 100) :- (fn [x y] 200) :* (fn [x y] 300)})
(print (+ NT 1 2) " " (- NT 1 2) " " (* NT 1 2) " " (- NT))
(var nx 5) (print (+ nx (do (set nx 1) nx) nx) " " (- nx nx nx))
(try (+ 1 2 "a") ([e] (print e)))
(try (- "a") ([e] (print e)))
(try (* 1 nil 3) ([e] (print e)))
(set nx 5) (print (+ nx (do (set nx 1) nx)) " " (< nx (do (set nx 0) nx)))
