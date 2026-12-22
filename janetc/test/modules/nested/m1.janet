(def x 5)
(defn f [] :m1f)
(defmacro mac [a] ~(+ ,a 1))
