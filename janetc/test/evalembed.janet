# eval of a form that holds a function.
(def env (make-env))
(eval-string "(defn sq [x] (* x x)) (def y (sq 7))" env)
(print ((env 'y) :value) " " (eval ~(,((env 'sq) :value) 9)) " " (first (eval ~(map ,(fn [x] (+ x 1)) [1 2]))))
