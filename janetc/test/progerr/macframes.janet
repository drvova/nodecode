# The frames of a macro that fails: its functions', then the macro's own.
(print "start")
(defn helper [form]
  (string form)
  (error (string "bad form " (length form))))
(defn deeper [form] (each x form (def f (fn [] x)) (string (helper form)) (f)))
(defmacro checked [& body]
  (def fib (fiber/new (fn in-fiber [] (string (deeper body))) :i))
  (resume fib)
  ~(do ,;body))
(defmacro outer [x] ~(do (checked ,x 2)))
(defn g []
  (print (outer 1)))
(g)
