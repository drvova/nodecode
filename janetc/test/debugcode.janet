# The code Janet's compiler makes for the functions of a program that names debug/step, and for
# code it evaluates: constants, operators, what macros put in the code, and redefinitions.
(defn dd [f] (debug/step f))
(var y "a")
(defn t [f] (pp (protect (f))))
(t (fn [] (+ y 2.0))) (t (fn [] (+ y -0.0))) (t (fn [] (/ 1 (+ 0 -0.0)))) (t (fn [] (/ 1 (* 5 -0.0))))
(t (fn [] (/ 1 -0.0))) (t (fn [] (def x -0.0) (/ 1 x))) (t (fn [] (/ 1 (get @{:a -0.0} :a)))) (t (fn [] (/ 1 (in '[-0.0] 0))))
(t (fn [] (get [1 2 3] 1.0))) (t (fn [] (def [a b] [1.0 2.0]) (+ a b))) (t (fn [] (< y 2.0))) (t (fn [] (blshift 1.0 2.0)))
(t (fn [] (def [[a]] [5]) a)) (t (fn [] (def f -) [(f 3) (/ 1 (f 0)) (map - [1 2])]))
(def two 2.0)
(t (fn [] [(compare (int/s64 2) two) (compare< (int/s64 1) two) (= compare cmp) (cmp 1 two)]))
# What a macro puts in the code: one object, and functions with the variables they have.
(defmacro shared [] (def b @"buf") ~(do (buffer/push (quote ,b) "x") (quote ,b)))
(defn f22 [] (shared))
(pp (f22)) (pp (f22)) (pp (shared))
(def k 50)
(defmacro mc [x] (def k 3) ~(,(fn [z] (+ z k)) ,x))
(defn f3 [] (mc 6))
(pp [(mc 5) (f3) (let [a 1] ((fn [] (+ a (mc 1)))))])
(defmacro counter [] (var n 0) ~[,(fn [] (++ n)) ,(fn [] n)])
(def [inc! now] (counter)) (inc!) (inc!)
(defn mk [] (counter))
(def [i2 n2] (mk)) (i2)
(pp [(now) (n2) ((get (mk) 1))])
# The functions of one top-level form.
(def fs (seq [i :range [0 3]] [(fn [] (+ i k)) (fn [] (* i k))]))
(pp (map (fn [[a b]] [(a) (b) (length (disasm a :bytecode)) (disasm b :constants)]) fs))
(pp (map (fn [[a b]] [((unmarshal (marshal a make-image-dict) load-image-dict)) (b)]) fs))
# Definitions evaluated in an environment.
(def e (make-env))
(defn ev [f] (def t (compile f e)) (if (function? t) (protect (t)) (t :error)))
(each f '[(var cnt 0) (set cnt (+ cnt 1)) (++ cnt) (do (++ cnt) cnt) (defn inc-v [] (+= cnt 1)) (inc-v) cnt
          (def b (error "x")) b (def b 2) b (def [p q] nil) p
          (do (def a 1) (if (= nil a) 1 2) (default a 4))]
  (def r (ev f))
  (pp (if (function? (get r 1)) :function r)))
(put e :redef true)
(each f '[(def r1 1) (def g (fn [] (+ r1 1))) (def r1 (+ r1 5)) (g) (var v 1) (var v (+ v 1)) v]
  (def r (ev f))
  (pp (if (function? (get r 1)) :function r)))
# Macros defined again.
(defmacro defmacros [& pairs] (each [n v] (partition 2 pairs) (eval ~(defmacro ,n [] ,v))) nil)
(defmacros ma 1 mb 2)
(defn f4 [] [(ma) (mb)])
(defmacros ma 100)
(pp [(f4) (ma)])
(setdyn :redef true)
(defmacro mm [x] ~(+ 1 ,x))
(pp (eval '(mm 1)))
(eval '(defmacro mm [x] ~(+ 2 ,x)))
(pp [(eval '(mm 1)) (macex1 '(mm 1)) ((dyn 'mm) :value) (type (((dyn 'mm) :ref) 0))])
