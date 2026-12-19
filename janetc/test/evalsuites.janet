# Compiler behaviour checked by Janet's suite-compile and suite-unknown, derived from
# specials.c, compile.c and boot.janet.

# Special forms win over local bindings in head position (compile.c janetc_special).
(let [do 3]
  (pp [do 1 2 3])
  (pp (do 1 2)))

# A macro used as a value is its expander function.
(pp (= ~(,defn 1 2) [defn 1 2]))
(pp (function? when))

# () and [] are one constant.
(pp (= (string '()) (string [])))

# An odd trailing &keys argument is dropped (fiber.c make_struct_n).
(defn f [x &keys ks] [x ks])
(pp (apply f [1 :a 2 :b]))

# compile reports lints into its fourth argument.
(defn lints-of [form]
  (def lints @[])
  (compile form (curenv) "evalsuites" lints)
  (map |(first (string/split " function " (get $ 3))) lints))
(def outer1 "a")
(defn g [x &opt y &named z] [x y z])
(pp (lints-of '(def outer1 "b")))
(pp (lints-of '(let [outer1 "b"] outer1)))
(pp (lints-of '(do (def x "b") (def x "c"))))
(pp (lints-of '(def [xxx [xxx yyy]] [1 [2 3]])))
(pp (lints-of '(g 1 2 :z)))
(pp (lints-of '(g 1 2 :w 3)))
(pp (lints-of '(f 1 :a)))
(pp (lints-of '(g 1 2 :z 3)))

# defglobal/varglobal and the :missing-symbol hook.
(defglobal 'dg 7)
(pp (eval 'dg))
(varglobal "vg" 8)
(pp (eval 'vg))
(setdyn :missing-symbol (fn [sym] (defglobal sym 10) (dyn sym)))
(pp (eval-string "(+ a 5)"))
(setdyn :missing-symbol nil)
(setdyn 'a nil)
(pp (protect (eval-string "(+ zz 5)")))
(pp *optimize*)
