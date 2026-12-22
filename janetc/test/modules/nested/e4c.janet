(print "c loading")
(defn f [] (import ./e4c))
(pp (first (protect (f))))
