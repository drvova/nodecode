# A def that names a C function is a constant of the calls made through it (compile.c), whose
# frames are those of direct calls. Naming propagate gives each top-level form an end of its own.
(def throw propagate)
(def fail error)
(def again fail)
(def at in)
(defn h [x] (again x))
(defn k [x] (at x 9))
(each f [h k] (try (f "xy") ([e fib] (debug/stacktrace fib e ""))))
(do (fail "z"))
