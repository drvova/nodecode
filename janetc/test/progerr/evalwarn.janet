# Warnings of forms that are run from their source, for an eval defined a macro they use.
(defmacro m [x] x)
(eval (tuple 'defmacro 'm '[x] '[+ x 1]))
(defn m2 [] (m 1))
(defn m [x] x)
(let [z 1] (defmacro inner [] z))
(print (m2) (m 5))
(eval '(def old :deprecated 3))
(print old)
