(def f (fiber/new (fn [] (yield 1)) :e))
(defn g [] (resume f))
(g)
(print "b")
