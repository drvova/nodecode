# A definition's own warning follows those of its body; one that does not compile gets none
(defn use [y]
  (def when 1) y)
(defmacro doc [z]
  (def loop 1) z)
(defn unless [y]
  (defn each [q]
   (def if-let 2) q) y)
(print (doc 4))
(defn pick [w] w)
(defn drop [w] (def take 1) w)
(defmacro use [y] (def when 2) (foo y))
