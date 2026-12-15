# Compile-time effects Janet observes at run time, since it compiles and runs each
# top-level form in turn.

# A macro that assigns a top-level var while expanding (issue #1191). if-let expands its
# else branch once.
(var cnt 0)
(defmacro upcnt [] (++ cnt))
(print (if-let [a true b true c true] :yes (upcnt)))
(print cnt)
(upcnt)
(print cnt)

# A definition made by a top-level eval of a constant form is visible to later code.
(def a (fn [x] x))
(setdyn *debug* true)
(def source '(defn a [x] (+ x x)))
(eval source)
(print (a 10))
(print (deep= (get (dyn 'a) :source-form) source))
(setdyn *debug* nil)
(eval '(def b 7))
(print (+ b 1))

# Quoted tuples keep the reader's positions; -> and ->> carry them into their expansion.
(def q '(x
  1))
(pp (tuple/sourcemap q))
(def e (macex1 (tuple '-> 0 '(x) '(y))))
(pp e)
(def [lx cx] (tuple/sourcemap (get e 1)))
(def [ly cy] (tuple/sourcemap e))
(print (and (= lx ly) (< cx cy)))
(pp (tuple/sourcemap ~(x ,1)))
