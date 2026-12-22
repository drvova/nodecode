# A module with a compile error stops the program where its import runs, not before.
(print "start")
(defn never [] (import ../modules/nested/badm))
(do (print "in do") (import ../modules/nested/badm))
(print "end")
