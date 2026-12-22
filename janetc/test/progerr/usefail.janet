# The form of a use is gone from the frames once its last module loads, after an eval too.
(eval '(def z 1))
(use ../modules/usefail)
(print z)
