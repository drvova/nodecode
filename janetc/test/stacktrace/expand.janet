# Calls made by macros are at the macro form; threaded steps keep their own positions, but
# not in a short-fn, whose body is expanded first.
(defn fail [x] (error (string "fail " x)))
(defmacro show [& body] ~(try (do ,;body) ([err fib] (debug/stacktrace fib err ""))))
(defmacro call-it [f] ~(string (,f 1)))
(defn user []
  (string 1)
  (call-it fail))
(show (user))
(show (string (-> 1
                  inc
                  (fail))))
(show (string (-?> 1
                   inc
                   (fail))))
(show (string (as-> 1 x
                    (inc x)
                    (fail x))))
(show (string (|(do $
                  (assert nil "short")) 1)))
(show (string ((juxt inc fail) 1)))
(show (string ((comp fail inc) 1)))
(show (string ((partial fail) 1)))
(show (string ((partial (fn [a b] (fail b)) 1) 2)))
(show (postwalk (fn [x] (if (number? x) (fail x) x)) [1 2]))
(->
  1
  ((fn [x]
     (string (fail x)))))
