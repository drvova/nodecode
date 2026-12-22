# A macro runs once for each form that calls it, with its lints, wherever the compiler looks at
# what it gives: for the parameters of a short-fn, for the operations Janet drops, for arity.
(defmacro lm [x] (maclintf :normal "lint of %v" x) (print "expand " x) ~(+ ,x 1))
(defmacro bad [x] (maclintf :strict "before %v" x) (error "boom"))
(defmacro mk [n] (print "mk " n) (if (= n 0) '(fn q [x y] [x y]) ~(mk ,(- n 1))))
(defmacro lp [x] ~(lp ,x))
(def lints @[])
(each src ["(do (lm 1) (lm 2) 3)" "(do (lm 1) (length nil) (lm 2) (in [1] 9) 3)" "(def h1 |(lm $))"
           "(tuple ;(map |(lm $) [1 2]))" "(do (def h |(lm $0)) (h 1 2))" "(do (def [a b] [1 (lm 2)]) a)"
           "(|(+ $0 $1) 1)" "(do (|(+ $0 $1) 1))" "(do (lm 9) (bad 1))" "|(bad $)" "|(lp $)" "(do (lp 1) 2)"
           "|(+ $-1)" "|(+ $10000)" "(def m1 (mk 1))" "(m1 1)" "((mk 1) 1)" "(do (def m (mk 0)) (m 1 2))"]
  (print src)
  (array/clear lints)
  (def r (compile (parse src) (curenv) "src" lints))
  (each l lints (printf "  %q" l))
  (if (function? r)
    (let [[ok v] (protect (r))] (printf "  %q %q" ok (if (function? v) :function v)))
    (printf "  %q" (r :error))))
# Operations dropped in macros too.
(defmacro drops [x & more] (def v 8) (in [1 4] 10) (+ nil v) (do (length nil) 1) x)
(defmacro- drops2 [x] (when x (< nil 1)) x)
(def drops3 :macro (fn [x] (+ nil 1) x))
(print (drops 1 2) (drops2 3) (drops3 4))
