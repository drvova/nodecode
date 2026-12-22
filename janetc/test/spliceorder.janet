# A call with splices evaluates the callee, then each argument left to right (compile.c),
# and reads a bare symbol's slot only when the arguments are pushed.
(var z 0)
(defn bump [] (++ z) [z])
(defn show [& xs] (pp xs))
(show ;(bump) z)
(show z ;(bump) z)
(print (+ ;(bump) z))
(show ;(bump) ;@[(first (bump))] z)
(show (first (bump)) ;[z] z)
# The start of a for comes before its end.
(for i (do (print 1) 0) (do (print 2) 1) (print "b"))
(defn for-sum [n] (var s 0) (for i 0 n (+= s i)) s)
(print (for-sum 10))
(pp (protect (for i nil 3 1)))
(var for-x 0)
(for i for-x (do (set for-x 2) 3) (print i))
(for i 0 2 (print i) (++ for-x))
