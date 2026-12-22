# A call of a function that a macro made for a definition is checked as it is compiled.
(defmacro mk [x] (if (= x 0) '(fn q [x y] 1) ~(mk ,(- x 1))))
(def a (mk 0))
(def b (mk 2))
(defn local [] (def z (mk 1)) (try (z 1) ([e] (print e))))
(local)
(b 1)
