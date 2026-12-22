# A module that macros load as they run.
(def x 11)
(defn f [a] (* a x))
(defmacro mm [a] ~(+ ,a 1))
