# An import in a block that may not run, and one after it of the same module.
(if (> 1 2) (import ./modules/impcount) (print "no"))
(import ./modules/impcount :as q)
(pp (q/g))
(when true (import ./modules/impcount :as z))
(import ./modules/impcount :as w)
(pp (w/g))
(pp (q/g))
