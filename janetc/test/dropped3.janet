# Operations dropped in forms with an import, whose names are not known, and in evaluated ones.
(defn f [] (+ 1 nil) (import ./modules/nested/cnt :as c) (use ./modules/nested/md) (length nil) 3)
(pp (f))
(do (import ./modules/nested/cnt :as q) (in [1] 5) (print "ok"))
(pp (eval '(do (import ./modules/nested/cnt :only [bump] :prefix "w/") (+ 1 nil) 3)))
# What an operation that is not dropped raises.
(pp (protect ((fn [] (import ./modules/nested/cnt) (in [1] 5)))))
