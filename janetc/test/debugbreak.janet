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
# disasm of a native function compiles its source form to bytecode (see disasm-native.janet).
(defn g [a b] a)
(def d (disasm g))
(pp [(d :min-arity) (d :max-arity) (d :vararg) (disasm g :bytecode)])
(def h (fn [a & r] a))
(pp (map |(disasm h $) [:max-arity :vararg :bytecode :symbolmap]))
(pp ((asm d) 1 2))
# A paren tuple built at run time is a call form for compile and eval.
(pp ((compile ['do ['def 'q 3] (tuple + 'q 1)])))
# Each :range iteration binds its variable afresh.
(pp (map (fn [f] (f)) (seq [i :range [0 3]] (fn [] i))))
