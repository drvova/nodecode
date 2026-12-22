# A call is checked when its form is compiled, against what an eval made of the function by then.
(defn f [a] a)
(each name '[f] (eval ~(defn ,name [a b c] @[a b c])))
(print "x")
(f 1)
