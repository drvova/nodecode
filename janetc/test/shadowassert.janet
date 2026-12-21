# A program's own assert macro with macex reachable (upstream suite-corelib): prelude code
# must not pick up the program's assert.
(defn chk [x e] x)
(defmacro assert :shadow [x &opt e] (def xx (gensym)) ~(do (def ,xx ,x) (,chk ,xx ,e) ,xx))
(pp (assert (macex1 '(+ 1)) "a"))
