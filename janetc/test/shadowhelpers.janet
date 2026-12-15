# Program bindings named like the runtime's internal helpers (kw, get, describe,
# make-struct) must not capture the helpers that generated code calls, whether at
# compile time (macros, &keys/&named) or at run time.
(defn kw [&keys {:k k}] k)
(defn named [&named x y] [x y])
(defn make-struct [& xs] :mine)
(defmacro twice [x] ~(do ,x ,x))
(print (kw :k 1))
(let [[x y] (named :x 2 :y 3)] (print x " " y))
(print (make-struct 1 2))
(let [get (fn [& _] :shadowed) t @{:a 1}]
  (print (t :a))
  (print (get 0)))
(defn describe [x] "mine")
(print (describe 1))
(twice (print :ok))
(def {:a a} {:a 5})
(print a)
# Runtime eval resolves names through the environment, so it sees the program's kw.
(print (eval '(kw :k 9)))
(print (eval '(+ 1 2)))
