# PEG captures, backtracking and errors, around byte-class repetitions and number captures.
(def g (peg/compile '{:num (number (some :d)) :sep (any (set " ,"))
                       :main (some (* :num :sep))}))
(pp (peg/match g "1, 22,333 4444"))
(pp (peg/match g "x1"))
(pp (peg/match '(* (some :d) -1) "123"))
(pp (peg/match '(* (at-least 3 :d) "x") "12x"))
(pp (peg/match '(* (any :a) (any :d) (capture (some :w))) "ab12cd"))
# Backtracking: the first choice captures then fails; its captures must be dropped.
(pp (peg/match '(+ (* (number :d+) "!") (* (number :d+) "?")) "42?"))
(pp (peg/match '(* (<- (any "a")) (+ (* (<- (some :d)) "z") (<- (some :d)))) "aa77"))
# Captures inside a repeated sequence that ends short are dropped.
(pp (peg/match '(* (any (* (<- :d) ",")) (<- :d+)) "1,2,34"))
# number with a base, signs, too many digits and non-decimal text still go the slow way.
(pp (peg/match '(number :w+ 16) "ff"))
(pp (peg/match '(number (* (? "-") :d+)) "-17"))
(pp (peg/match '(number :d+) "1234567890123456789"))
(pp (peg/match '(number (* :d+ "." :d+)) "3.25"))
(pp (peg/match '(number :d+) "0012"))
(pp (peg/match '(number (some (set "0123456789_"))) "1_000"))
# Repetition limited by sub and narrowing.
(pp (peg/match '(sub (capture 3) (capture (some :d))) "123456"))
(pp (peg/match '(* (some (set "ab")) (position)) "abba!"))
# Errors.
(pp (protect (peg/match '(error (number :d+)) "12")))
(pp (protect (peg/match '(* "a" (error)) "a\nb")))
(pp (protect (peg/compile '(some :nope))))
(pp (protect (peg/compile '{:x 1})))
(pp (protect (peg/match '(number :d 40) "1")))
