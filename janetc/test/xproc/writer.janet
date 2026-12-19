# Marshals closures to a file; reader.janet, a separately built program, calls them.
(defn helper [x] (* x 10))
(defn make [a]
  (var count 0)
  (fn [b] (++ count) (+ (helper a) b count)))
(defn counter [start]
  (var n start)
  [(fn [] (++ n)) (fn [] n)])
(defn fact [n] (if (< n 2) 1 (* n (fact (dec n)))))
(defn outer [a] (fn [b] (fn [c] (+ a b c))))
(defn greet [who &opt punct] (string "hello " who (or punct "!")))
(defn sum [& xs] (reduce + 0 xs))
(defn tbl [t] (fn [k] (get t k)))
(defn with-defn [a]
  (defn inner [] (++ (a 0)))
  inner)
(def f (make 3))
(f 1)
(def [inc get] (counter 5))
(inc)
(def on-stack (do (var a 1) (defn b [x] (+ a x)) b))
(def from-let (let [p 10 q 20] (fn [] (+ p q))))
(def from-eval (eval '(let [k 5] (fn [z] (+ z k)))))
(def from-compile ((compile '(fn [w] (- w 1)))))
(defn pair [] (var x 0) (var y 0) [(fn [] (++ x) y) (fn [] (++ y) x)])
(def [px py] (pair))
(def path (string (os/getenv "JANETC_TEST_TMP" ".") "/closures.jimage"))
(spit path (make-image @{:f f :inc inc :get get :fact fact :outer outer :middle (outer 1)
                         :innermost ((outer 1) 2) :greet greet :sum sum :tbl (tbl @{:x 1})
                         :with-defn (with-defn @[10]) :anon (fn [x] (* x x))
                         :on-stack on-stack :from-let from-let :from-eval from-eval
                         :from-compile from-compile :px px :py py}))
# Fibers (marsh.c LB_FIBER): new and dead fibers of native closures, and fibers suspended
# in bytecode functions (here closures that went through marshal/unmarshal, which run on
# the bytecode interpreter), with nested frames and a closure over a live frame.
(defn walk [n]
  (var acc 0)
  (defn step [i] (set acc (+ acc i)) (yield acc))
  (for i 0 n (step i))
  [:done acc])
(def bc-walk (unmarshal (marshal (fn [] (walk 4)))))
(def suspended (fiber/new bc-walk))
(resume suspended) (resume suspended)
(def gen (asm '{:arity 0 :slotcount 3
  :bytecode [(ldi 0 0) :loop (ltim 1 0 3) (jmpno 1 :done) (sig 2 0 3) (addim 0 0 1) (jmp :loop)
             :done (ldi 0 99) (ret 0)]}))
(def asm-fiber (fiber/new gen))
(resume asm-fiber)
(def dead (fiber/new (fn [] :finished)))
(resume dead)
(spit (string (os/getenv "JANETC_TEST_TMP" ".") "/fibers.jimage")
      (marshal @{:new (fiber/new (fn [x] (yield (+ x 1)) (* x 10)))
                 :suspended suspended :asm asm-fiber :dead dead}))
(print "wrote")
