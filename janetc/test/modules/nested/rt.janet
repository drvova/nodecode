(print "rt")
(defn inner [x] (+ x nil))
(defn- outer [] (inner 1) 2)
(do (outer) 1)
