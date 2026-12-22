# require runs a module in a new environment: its dynamic bindings stay there, and eval, dyn and
# macex called while it loads see its definitions.
(setdyn :from-main 1)
(def main-name 1)
(import ./modules/menv :as m)
(pp (dyn :from-module)) (pp (dyn :from-main)) (print (dyn :current-file))
(pp m/expanded) (pp m/got) (pp (m/look))
(pp (get (dyn 'm/own) :value)) (pp (table? (table/getproto (dyn 'm/own))))
(pp (dyn 'm/hidden)) (pp (dyn 'm/made))
(pp (eval '(m/twice (+ m/own 1))))
(pp (m/call-hook 2)) (pp (eval '(m/hook 3)))
# varfn works on the running environment, so this makes a hook of the program's.
(m/rebind)
(pp (m/call-hook 2)) (pp ((get-in (dyn 'hook) [:ref 0]) 4))
(pp (try (do (import ./modules/menvfail) 1) ([e] e)))
(print (dyn :current-file) " " (dyn :from-main))
