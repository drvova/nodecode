# Errors in a closure called by map (a boot.janet function in Janet) and in arithmetic.
(defn check [x]
  (if (= x 3)
    (+ x nil)
    x))
(defn run [xs]
  (def out (map (fn [x] (check x)) xs))
  (length out))
(do (run [1 2 3]))
