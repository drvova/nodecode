(defn inner [x]
  (+ x 1)
  (error (string "bad " x)))
(defn middle [x]
  (inner (* x 2))
  (print "after"))
(defn tailer [x] (inner x))
(defn outer [] (middle 3) 1)
(print "start")
(if (os/getenv "T") (tailer 5) (outer))
