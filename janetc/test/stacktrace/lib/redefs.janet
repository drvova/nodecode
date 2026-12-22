(defmacro when :shadow [& xs] ~(do ,;xs))
(defn map [f x]
  (when (f x) 1))
