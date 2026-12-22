# The lookups of a pattern are at the position of the form it is in.
(defn f [x]
  (print 1)
  (def [a b] x)
  a)
(defn g [[a b]] a)
(defn h [x] (let [{:a [y]} x]
   y))
(each c [|(f nil) |(g 5) |(h {}) |(h 1)]
  (def fb (fiber/new c :e))
  (debug/stacktrace fb (resume fb) ""))
(+ 1
   (do
  (def [a] 1) a))
