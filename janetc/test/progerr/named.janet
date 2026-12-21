(print "start")
(defn f [a &named b] a)
(f 1 :b)
(f 1 :c 2)