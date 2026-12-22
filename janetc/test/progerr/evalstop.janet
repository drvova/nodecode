# A definition given to eval that does not compile raises where it is evaluated.
(print "runs")
(eval '(defn k [x] (undefined-thing 1)))
(print "never")
