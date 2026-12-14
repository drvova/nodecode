# A grammar applied many times: compile once, match often.
(def g (peg/compile '{:num (number (some :d)) :sep (any (set " ,"))
                       :main (some (* :num :sep))}))
(def text (string/join (map string (range 200)) ", "))
(var total 0)
(for i 0 300 (each x (peg/match g text) (set total (+ total x))))
(print total)
