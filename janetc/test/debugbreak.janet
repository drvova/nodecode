# debug/fbreak on a named function: the call raises a debug signal before the body runs.
(defn add1 [x] (+ x 1))
(debug/fbreak add1 0)
(def f (fiber/new (fn [] (add1 41)) :d))
(pp (resume f))
(pp (fiber/status f))
(pp (resume f))
(pp (fiber/status f))
(debug/unfbreak add1)
(pp (add1 1))
(pp (protect (debug/fbreak 1)))
# disasm reports only the arity of a native function, which has no bytecode to assemble.
(defn g [a b] a)
(def d (disasm g))
(pp [(d :min-arity) (d :max-arity) (d :vararg) (disasm g :bytecode)])
(pp (disasm (fn [a & r] a)))
(pp (protect (asm d)))
# A paren tuple built at run time is a call form for compile and eval.
(pp ((compile ['do ['def 'q 3] (tuple + 'q 1)])))
# Each :range iteration binds its variable afresh.
(pp (map (fn [f] (f)) (seq [i :range [0 3]] (fn [] i))))
