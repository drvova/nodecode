# What a macro prints is shown once, also that of the form whose expansion fails.
(defmacro m [x] (print "m " x) x)
(defmacro bad [x] (print "bad " x) (error "no"))
(eval (tuple 'def 'zz 1))
(def y (m zz))
(defn f [] (m 3) (bad 2))
(print "never")
