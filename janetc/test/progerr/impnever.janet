# The forms before run; an import that has not run leaves its names unknown.
(print "a")
(when false (import ../modules/nested/m1))
(print "b")
(defn later [] m1/x)
(print "not reached")
