# A function with no free variables that refers to itself: in a Chez 10.3 vfasl boot file such a
# closure was copied twice, so the function differed from the value it returns.
(defn depth [] (length (debug/stack (fiber/current))))
(defn me [] me)
(pp (= me (me)))
(def t @{me :found})
(pp (get t (me)))
(defn fact [n] (if (< n 2) 1 (* n (fact (- n 1)))))
(pp (fact 10))
(pp (> (depth) 0))
