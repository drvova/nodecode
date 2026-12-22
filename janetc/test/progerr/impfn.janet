# An import in a function binds nothing the same function can name.
(print "start")
(defn g [] (import ../modules/nested/m1) (print m1/x))
(g)
