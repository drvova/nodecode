(defmacro when [c & b] ~(if ,c (do ,;b)))
(defmacro m [] 1)
(defmacro m [] 2)
(defn f [x] x)
(defn case [x] x)
(defmacro lints [x] (maclintf :normal "lint %v" (length x)) x)
(defn g [y]
  (lints (+ y
   1))
  (when y (undefined-fn 1)))
