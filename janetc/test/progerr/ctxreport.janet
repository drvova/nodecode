# What run-context prints to stderr with its default handlers, and its other options.
(defn chunker [& strs]
  (def q (array ;strs))
  (fn [buf p] (when (next q) (buffer/push buf (q 0)) (array/remove q 0)) nil))
# default handlers print to stderr
(run-context {:env (make-env) :source "a script" :chunks (chunker "(def a 1)\n  (nope)\n(error \"boom\")\n(defmacro mm [] (error \"in mac\"))\n(mm)\n(print :fine)\n(yield 1)")})
(run-context {:env (make-env) :source "a script" :chunks (chunker "(print 1)\n (print 2))\n(print 3)")})
(run-context {:env (make-env) :source "a script" :chunks (chunker "(print 1)\n (print 2")})
(run-context {:env (make-env) :source "a script" :chunks (chunker "(defmacro old {:deprecated :normal} [] 1)\n (old)(defn when [x] x)")})
# parser object
(def pt @{:forms @['(print "from parser") '(def x 1) 'x] 
  :consume (fn [self buf &opt i] (length buf)) :produce (fn [self &opt wrap] (def f (in (self :forms) 0)) (array/remove (self :forms) 0) [f])
  :status (fn [self] :root) :has-more (fn [self] (not (empty? (self :forms)))) :eof (fn [self]) :where (fn [self] [1 1]) :flush (fn [self]) :error (fn [self])})
(run-context {:env (make-env) :parser pt :chunks (chunker "zz") :on-status (fn [f x] (pp x))})
# chunks results
(var n 0)
(run-context {:env (make-env) :on-status (fn [f x] (pp [(fiber/status f) x]))
  :chunks (fn [buf p] (++ n) (case n 1 (do (buffer/push buf "(+ 1") nil) 2 :cancel 3 (do (buffer/push buf "(dyn :current-file)") [:source "other.janet"]) 4 (do (buffer/push buf "(dyn :current-file) ") nil) 5 (do (buffer/push buf "(parser/where nil)" ) nil) nil))})
(print n)
(pp (run-context {:env (make-env) :on-status (fn [f x] (pp x)) :chunks (chunker "1 (quit 42) 3 4")}))
(pp (run-context {:env (make-env) :on-status (fn [f x] (pp x)) :chunks (chunker "1 (quit) 3 4")}))
# lint levels
(run-context {:env (table/setproto @{:lint-error :strict} root-env) :chunks (chunker "(defn f [x] 1)\n(print :no)") :source "a file"})
(run-context {:env (table/setproto @{:lint-warn :strict} root-env) :chunks (chunker "(defn f [x] 1)\n(print :yes)") :source "a file"})
(run-context {:env (table/setproto @{:lint-warn :none} root-env) :chunks (chunker "(def when 1)\n(print :yes)") :source "a file"})
# streaming
(run-context {:env (make-env) :on-status (fn [f x] (print "got " x)) :chunks (let [q @["(print \"a\") (print \"b" "\") 1" "2 " "3"]] (fn [buf p] (if (empty? q) (print "end") (do (print "chunk") (buffer/push buf (q 0)) (array/remove q 0))) nil))})
