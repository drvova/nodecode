(defn f [x] (def g (get {:a 1} x)) (g ;[1 2]))
(f :zz)
