(defmacro m [x] (yield x))
(print "before")
(m 1)
