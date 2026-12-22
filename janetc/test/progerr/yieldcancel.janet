# A task that yielded waits; cancelling it raises in it.
(def f (ev/spawn (defer (print "cleanup") (yield 1)) (print "no")))
(ev/sleep 0)
(print (fiber/status f))
(ev/cancel f "x")
(print "main ends")
