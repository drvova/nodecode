(print "evalbad loads")
(defmacro qq [] (error "x"))
(defn z [] (qq))
