# A program that names propagate keeps the tail calls of its forms in a trace.
(defn f [x] (error x))
(defn g [x] (f x))
(when (os/getenv "NOPE") (propagate 1 (fiber/current)))
(do (def q 1) (g q))
