(defmacro again [x] ~(again ,x))
(print "before")
(again 1)
