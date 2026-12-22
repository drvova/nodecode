# A macro fails in the code it evaluates, once the forms before it have run.
(def cache @{})
(defmacro bad [] (eval '(error "inside")))
(print "before")
(bad)
(print "never")
