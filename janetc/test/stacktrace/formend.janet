# Naming propagate gives each top-level form an end of its own. A form that ends with a call of
# a boot.janet function is still gone from the trace, whatever that function calls.
(defn pass [x fib] (propagate x fib))
(defn fail [x] (error (string "fail " x)))
(try (map (fn [x] (string (fail x))) [1]) ([err fib] (debug/stacktrace fib err "")))
(let [x 2] (sorted @[2 1] (fn [a b] (string (fail x)))))
