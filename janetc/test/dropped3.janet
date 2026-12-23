# Operations dropped in forms with an import, whose names are not known.
(defn f [] (+ 1 nil) (import ./modules/nested/cnt :as c) (use ./modules/nested/md) (length nil) 3)
(pp (f))
(do (import ./modules/nested/cnt :as q) (in [1] 5) (print "ok"))
# What an operation that is not dropped raises.
(pp (protect ((fn [] (import ./modules/nested/cnt) (in [1] 5)))))

# A lookup of a binding pattern goes too when what reads it does.
(defmacro tried [& b] ~(pp (protect (do ,;b))))
(tried ((fn [[a b]] :r) 2))
(tried ((fn [[a b]] (def v b) :r) 2))
(tried ((fn [[a b]] (def v b) (print "x") :r) 2))
(tried ((fn [[a b]] (def v b) (def w v) :r) 2))
(tried ((fn [[a b]] (def v (+ b 1)) :r) 2))
(tried ((fn [{:a a}] (def v a) :r) 2))
(tried ((fn [x] (def [a b] x) :r) 2))
(tried ((fn [x] (def [a b] x) (def v b) :r) 2))
(tried ((fn [x] (def [a [b]] x) (def v b) :r) 2))
(tried ((fn [x] (def {:a a} x) (def v a) :r) 2))
(tried ((fn [x] (def y (in x 7)) (def v y) :r) "a"))
(tried ((fn [x] (def y (+ x 7)) (def v y) :r) :a))
(tried ((fn [x] (def y (+ x 7)) (var v y) (set v y) :r) :a))
(tried ((fn [x] (def y (+ x 7)) (def z [y]) :r) :a))
(tried ((fn [x] (def [a & b] x) (def v b) :r) 2))
(tried ((fn [x] (var [a b] x) (def v b) :r) 2))
(tried ((fn [x] (var [a b] x) (set a b) :r) 2))
(tried ((fn [x] (let [[a b] x v b] :r)) 2))
(tried ((fn [[a b]] (when true (def v b) 1) :r) 2))
(tried (loop [[a b] :in [1 2]] (def v b)) :r)
(tried (each [a b] [1 2] (def v b)) :r)
(tried (each [a b] [1 2] (def v b) (print v)) :r)
(defmacro twice-bound [read] ~(do (def [a b] 2) (def v b) ,(if read 'v :r)))
(tried ((fn [] (twice-bound false))))
(tried ((fn [] (twice-bound true))))
(tried ((fn [x] (def [a b] x) (def v b) (fn [] v)) 2))
(tried ((fn [x] (def [a b] x) (def v b) (fn [] :r) 1) 2))
(tried ((fn [x] (def [a [b c]] x) (def v c) a) [1 2]))
(tried ((fn [x] (def [a [b c]] x) (def v c) c) [1 2]))
(tried ((fn [&named p] (def [a b] p) (def v b) :r) :p 2))
(tried ((fn [x] (when-let [[a b] x] (def v b) :r)) 2))
# The key of one that goes is evaluated.
(pp ((fn [x] (def {(do (print "k") :a) a} x) :r) 2))
(pp ((fn [x] (def {(do (print "k") :a) a} x) (def v a) :r) {:a 1}))
(pp ((fn [x k] (def {k a} x) (def v a) :r) 2 :a))
(defn itself [x] x)
# A tuple, an array, a table or a struct as a top-level form.
[(do (* (itself 1) nil 2) (print "tuple"))]
[1 (try (error "e") ([err] (eachk k [5 6] (* (itself k) nil 2)) (print "in try")))]
@[(do (in (itself 1) :a) (print "array"))]
{:a (do (< (itself 1) (itself nil)) (print "struct"))}
@{:a (do (+ (itself :x) 1) (print "table"))}
@{(do (+ (itself :x) 1) (print "key") :k) 1}
[[(do (* (itself 1) nil 2) (print "inner"))]]
[(print "kept") (when (itself true) (def v (* (itself 1) nil)) (print "v") 1)]
(pp (protect (eval '[(do (* (itself 1) nil 2) (print "eval") 3)])))
(pp (protect (eval '[(+ 1 (itself nil))])))
