# A macro defined inside a form is a function there, with a warning.
(defn f [x]
  (defmacro twice [y] ~(+ ,y ,y))
  (twice x))
(pp (f 'z))
(do
  (def g :macro (fn [y] [y]))
  (pp (g 1)))
