# A module whose top-level form yields ends the form that imports it, not the program.
(import ../modules/ends/yf) (print :next)
(do (import ../modules/ends/yq :exit true) (print :not-run))
(print :not-run)
