(print "b loading")
(import ./e4a)
(def bv [e4a/av 2])
(defn self [] (import ./e4b) :selfok)
