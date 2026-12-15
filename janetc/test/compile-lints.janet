# compile reports dead code behind a constant condition, and short-fn's eager
# macro expansion turns a (-- x) set target into an invalid l-value.
(defn lints-of [form]
  (def lints @[])
  (def r (compile form (curenv) "t" lints))
  [(function? r) (length lints)])
(pp (lints-of '|(when-with [_ nil] (print $3))))
(pp (lints-of '(fn [] (if false (print 1) 2))))
(pp (lints-of '(fn [] (if true 1))))
(pp (lints-of '(fn [x] (if x 1 2))))
(pp (lints-of '(fn [] (if-let [a 1 b 2] (+ a b) 0))))
(pp (lints-of '|(-- (-- $))))
(pp (lints-of '(fn [x] (-- (-- x)))))
(pp (if-let [[a b] [1 2] c 3] (+ a b c) :no))
(pp (if-let [a nil] 1 :no))
