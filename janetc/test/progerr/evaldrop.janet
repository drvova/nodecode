# Operations dropped in an evaluated form with an import, which finds its module as it runs.
(pp (eval '(do (import ../modules/nested/cnt :as c :only [bump]) (+ 1 nil) 3)))
(pp (eval '(c/bump)))
(eval '(do (use ../modules/nested/cnt) (+ 1 nil) (in [1] 5)))
