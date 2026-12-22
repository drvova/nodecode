# What evaluated definitions import (progerr/evaldefs), with some of its own.
(print "evald loads")
(def x 1)
(defn y [a] (* a 2))
(defmacro inc2 [a] ~(+ ,a 2))
(eval '(defn ff [a] (+ a nil)))
(eval '(def w 5))
