# defer, edefer, with and with-dyns run their body in a fiber: a return runs the cleanup, and
# the error of a later call still shows every frame.
(defn f [x]
  (prompt :a (defer (print "d") (with [a @{:close (fn [_] (print "closed"))}] (return :a x)))))
(defn g [x]
  (with-dyns [:x x]
    (edefer (eprint "edefer")
      (if (= x (dyn :x)) (error (f x))))))
(defn h [x] (def r (defer (eprint "defer") (g x))) (print r) r)
(h (f 3))
