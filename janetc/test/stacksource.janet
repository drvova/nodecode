# debug/stack frames carry :source, :source-line and :source-column: the function form's
# position, then that of the latest call the function made (as Janet's pc does).
(defn src? [fr] (and (fr :source) (string/has-suffix? "stacksource.janet" (fr :source))))
(defn show [fr]
  (print (fr :name) " " (src? fr) " " (fr :source-line) ":" (fr :source-column)))
(defn inner [a]
  (def st (debug/stack (fiber/current)))
  (show (get st 1))
  (show (get st 2))
  a)
(defn outer [x]
  (+ 1
     (inner x)))
(print (outer 2))

# A function parked in yield reports the yield call.
(def f (fiber/new (fn named-fn [] (yield 1)) :y))
(resume f)
(show (first (debug/stack f)))

# The frames of a failed fiber point at the failing call; debug/stacktrace prints them.
(defn bad [] (error "oops"))
(defn mid [] (bad) 1)
(def g (fiber/new mid :e))
(resume g)
(map show (slice (debug/stack g) 0 2))
(def buf @"")
(with-dyns [*err* buf] (debug/stacktrace g (fiber/last-value g) ""))
(each line (string/split "\n" buf)
  (unless (empty? line) (print (peg/replace-all '(* "[" (thru "]")) "[src]" line))))

# In a short-fn, whose macros are expanded first, an error in a quasiquote is at the quasiquote.
(defn position [f]
  (def fib (fiber/new f :e)) (resume fib)
  (def fr (find |(not ($ :c)) (debug/stack fib)))
  (print (fr :source-line) ":" (fr :source-column)))
(position |(do $& (quasiquote ((unquote (assert false "e"))))))
(position |(do $& ~(a ,(assert false "e"))))
(position |(do $& ~[1 [2 ,(assert false "e")]]))
(position |(do $& [(assert false "e")]))
(position |(do $& ~(a ,(error "e"))))
