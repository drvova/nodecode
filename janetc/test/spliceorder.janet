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
