# A macro that fails in a module an import loads as the program runs: the import fails with the
# macro's fiber, whose status and frames it keeps.
(print "start")
(defn attempt [f]
  (def fib (fiber/new f :a))
  (def r (resume fib))
  (print (fiber/status fib) " " r)
  (debug/stacktrace fib r ""))
(attempt (fn [] (import ../modules/nested/macfail) 1))
(attempt (fn [] (import ../modules/nested/macsig) 1))
(do (import ../modules/nested/macfail) 1)
