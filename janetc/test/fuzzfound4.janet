# Cases from differential fuzzing (round 3) and the tuple-built macro fix, checked against
# Janet 1.43.1.
# 2^53 reached by float arithmetic is the same table key as the literal 2^53.
(def t @{})
(put t (dec 9007199254740993) 1)
(put t (max 3.7 9007199254740992) 2)
(put t (* 1.0 -9007199254740992) 3)
(put t -9007199254740992 4)
(pp (sort (pairs t)))
(pp (from-pairs (map (fn [x] [x (type x)]) @[(dec 9007199254740993) (max 3.7 9007199254740992)])))
# Macros that build code with tuple: a run-time tuple is a paren tuple, so a call.
(defmacro m1 [] (tuple '+ 1 2))
(pp (m1))
(defmacro m2 [] (tuple 'fn ['x] (tuple '* 'x 2)))
(pp ((m2) 21))
(defmacro m3 [name] (tuple 'defn name (tuple 'a 'b) (tuple '- 'a 'b)))
(m3 sub)
(pp (sub 10 4))
(defmacro m4 [v] (tuple 'let (tuple 'z v) (tuple 'array 'z [(quote quote) 'z])))
(pp (m4 5))
(defmacro m5 [x] (tuple/type x))
(pp [(m5 [1]) (m5 (1 2)) (tuple/type '[a]) (tuple/type (tuple 1)) (tuple/type (parse "[1]"))])
(defmacro m6 [& body] (postwalk (fn [x] (if (= x 'ZZ) 7 x)) (tuple 'do ;body)))
(pp (m6 (let [a ZZ] [a ZZ])))
(defmacro m7 [] (tuple 'try (tuple 'error 3) (tuple (tuple 'e) (tuple '+ 'e 1))))
(pp (m7))
(defmacro m8 [] (tuple 'seq (tuple 'i :range [0 3]) (tuple '* 'i 'i)))
(pp (m8))
(pp (eval (tuple '+ 1 2)))
(pp (eval ['+ 1 2]))
# A paren tuple called with an index looks it up.
(def catch '([e] e))
(pp [(catch 0) (catch 1)])
# Docstrings show bracket parameters with their brackets.
(defn g2 [[a b] &opt [c d] e] [a b c d e])
(print ((dyn 'g2 {}) :doc))
# macex of forms janetc compiles itself, where the expansion makes no gensym and splices no
# function value.
(pp (macex '(def- a 1)))
(pp (macex '(var- a 1)))
(pp (macex '(defn f "doc" [a b] (print a b))))
(pp (macex '(defn- g [a] a)))
(pp (macex '(defmacro h [x] x)))
(pp (macex '(loop [] (print 1))))
