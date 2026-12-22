# The locals of a frame whose value only an operation that Janet drops reads, or nothing: one that
# holds the result of a call is there.
(defn show [fib]
  (each fr (debug/stack fib)
    (eprint (fr :name) " " (fr :source-line) ":" (fr :source-column) " "
            (string/format "%q" (sort (keys (or (fr :locals) @{})))))))
(defmacro st [& body] ~(let [f (fiber/new (fn w [x] ,;body))] (resume f 5) (show f)))
(st (def k (string x)) (yield x) 4)
(st (def k (string x)) (+ k nil) (yield x) 4)
(st (def k (string x)) (def u (+ k nil)) (yield x) 4)
(st (def k (+ x 1)) (+ k nil) (yield x) 4)
(st (def k (+ x 1)) (def j (+ k 1)) (yield x) 4)
(st (def k (string x)) (if x (+ k nil) 3) (yield x) 4)
(st (def k (+ x 1)) (if x (+ k nil) 3) (yield x) 4)
(st (def k (string x)) (in k 100) (def m (string 1 2)) (yield x) 4)
(st (def k (if x (string 1) 2)) (def j (if x 1 2)) (yield x) 4)
(st (def k (let [z 1] (string z))) (def j (map inc [1])) (def l (length "a")) (yield x) 4)
(st (def k (yield 1)) (+ k nil) (get x 0) (yield x) 4)
(st (def k [x 1]) (def j (first [1 2])) (def l (or nil (in [1] 0))) (yield x) 4)
(defn f [x] (def y (* x 2)) (+ x nil) (error (string "e" x)))
(defn g [x] (def a (in x 99)) (f 1) 3)
(g [1])
