# Code compiled while the program runs has frames: its functions, and "thunk" for each form.
(defmacro show [& body] ~(try (do ,;body) ([err fib] (debug/stacktrace fib err ""))))
(def bad (eval '(defn bad [x] (string x) (error "bad"))))
(show (string (bad 1)))
(show (eval '(do (defn inner [y] (+ y nil)) (string (inner 1)))))
(show (eval-string "(defn two [z]\n  (string z)\n  (error :two))\n(string (two 1))"))
(show (eval-string "(defn t [n] (if (= n 0) (error :zero) (t (- n 1))))\n(t 3)"))
(show ((compile '(do (string 1) (error "compiled")) (fiber/getenv (fiber/current)) "named")))
# A tail call into evaluated code, and out of it.
(defn out [] (string (error "out")))
(defn enter [f] (f))
(show (string (enter (eval ~(fn [] (,out))))))
# A fiber in evaluated code.
(show (string (eval '(resume (fiber/new (fn kid [] (string (error "kid"))) :i)))))
(def loops (eval '(fn loops [] (each x [1 2] (def f (fn [] x)) (if (= x 2) (error (f)))))))
(show (loops))
(string (eval '(do (def g (fn g [] (error "end"))) (string (g)))))
