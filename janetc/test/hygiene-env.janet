# An environment without the core as its prototype sees no core names; evaluated definitions
# keep the core meaning a name had when they were made.
(pp (protect (eval '(count odd? [1]) @{})))
(pp (protect (eval '(when true 1) @{})))
(def e (make-env))
(eval '(defn helper [x] (when x (count odd? x))) e)
(eval '(defmacro when [& _] :none) e)
(eval '(defn helper2 [x] (when x (count odd? x))) e)
(pp (eval '[(helper [1 2 3]) (helper2 [1])] e))
(eval '(defn count [& _] :c) e)
(pp (eval '[(helper [1 2 3]) (count)] e))
(pp (eval '(count odd? [1 2 3])))
