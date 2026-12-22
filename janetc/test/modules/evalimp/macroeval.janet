(defmacro atb [x] (eval ~(+ ,x 100)))
(def two (atb 2))
(def z 3)
