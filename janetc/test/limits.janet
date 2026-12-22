# Limits of Janet's bytecode: closures in a function and slots a closure can name.
(defn t [f] (def r (compile f)) (pp (if (function? r) :ok r)))
(defn many [n] ~(fn [] ,;(seq [i :range [0 n]] ~(fn [] ,i))))
(t (many 256)) (t (many 257))
(t ~(do ,;(tuple/slice (many 256) 2))) (t ~(do ,;(tuple/slice (many 257) 2)))
(t ~(fn [] ,;(seq [i :range [0 300]] ~(def ,(symbol "a" i) ,i)) (fn [] a5)))
(defn vars [n k] ~(fn [] ,;(seq [i :range [0 n]] ~(var ,(symbol "a" i) ,i)) (fn [] ,(symbol "a" k))))
(t (vars 200 199)) (t (vars 300 5)) (t (vars 300 299))
(print "end")
