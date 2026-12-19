# debug/stack frames of natively compiled functions: :name, :function and :locals.
# Called on the current fiber, the first frame is debug/stack itself, as in Janet.
(defn names [stack] (map |($ :name) stack))

(defn inner [a b]
  (def stack (debug/stack (fiber/current)))
  (def top (get stack 1))
  (print "name " (top :name))
  (print "function " (= inner (top :function)))
  (print "a " (get-in top [:locals 'a]) " b " (get-in top [:locals 'b]))
  (pp (names stack))
  (+ a b))
# Not a tail call: Janet drops a tail-calling frame, janetc keeps it.
(defn outer [x] (+ 0 (inner x (* 2 x))))
(print (outer 5))

# An upvalue read by a closure parked at a yield.
(def f (fiber/new
         (fn []
           (def secret 48879)
           (var count 0)
           (def capt (fn [] (yield :paused) (++ count) secret))
           (yield capt))
         :y))
(def capt (resume f))
(def g (fiber/new capt :y))
(resume g)
(def fr (first (debug/stack g)))
(print "secret " (get-in fr [:locals 'secret]) " count " (get-in fr [:locals 'count]))
(resume g)
(print "after " (length (debug/stack g)))

# A caught error unwinds recorded frames.
(defn thrower [] (error "boom"))
(try (thrower) ([e] (print "caught " e)))
(pp (names (debug/stack (fiber/current))))
