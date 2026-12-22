(eval '(defmacro dbl [x] ~(* 2 ,x)))
(def three (dbl 21))
