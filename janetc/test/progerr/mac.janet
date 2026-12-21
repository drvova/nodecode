(print "start")
(defmacro m [a b] ~(+ ,a ,b))
(defn g []
  (print (m 1)))
(g)
