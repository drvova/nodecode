(print "up")
(upscope
  (defn g [x] (error x))
  (print "z")
  (upscope (g :boom)))
