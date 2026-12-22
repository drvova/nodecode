# Frames of files and forms run while the program runs, and debug/stack in evaluated code.
(defmacro show [& body] ~(try (do ,;body) ([err fib] (debug/stacktrace fib err ""))))
(show (dofile "failing.janet"))
(show (require "./failing"))
(show (string (eval '(macroexpand-fails))))
(eval '(defmacro m [x] (string x) (error "macro")))
(show (eval '(string (m 1))))
(defn frame [] (get (debug/stack (fiber/current)) 2))
(def f (eval '(fn g [a b]
                (def c (+ a b))
                (def fr (frame))
                [(fr :name) (type (fr :function)) (get-in fr [:locals 'a]) (get-in fr [:locals 'c]) c b])))
(pp (f 1 2))
(string (eval '(do (string 1) (error "end"))))
