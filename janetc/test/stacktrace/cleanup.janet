# Frames of the functions boot.janet's cleanup macros run their bodies in, of a loop's body and
# of an imported module, each at its own position.
(import ../modules/realprog/shapes)
(defn close [x] (print "closing " x))
(defn work [n]
  (with-dyns [:depth n]
    (with [r n close]
      (each x [1 2]
        (shapes/boom (if (= x 2) nil x))))))
(defer (print "last")
  (edefer (print "failed")
    (work 3)))
