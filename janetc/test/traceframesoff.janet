# A program that uses debug/stack (no uncaught-error frames) and traces a function with no free
# variables: in a Chez 10 executable such a function could be duplicated, so trace marked a
# copy that was never called (upstream suite-io).
(defn depth [] (length (debug/stack (fiber/current))))
(let [b @""]
  (defn dummy [a bb c] (+ a bb c))
  (trace dummy)
  (defn errout [arg] (buffer/push b arg))
  (pp (with-dyns [*err* errout] (dummy 1 2 3)))
  (pp b))
(def t @{})
(defn k [] 1)
(put t k :found)
(pp (get t k))
(pp (> (depth) 0))
