# Language features beyond the proof of concept: break, loop/seq/generate, match,
# import/use, prototypes, &keys/&named, fiber flags, safety and number semantics.

(import ./modules/geom)
(import ./modules/geom :as g)
(print "import: " (geom/area 3 4) " " (g/scaled-area 2 3))
(geom/twice (prin "x"))
(print)

# break out of while, each and a function body
(var n 0)
(while true (++ n) (if (= n 5) (break)))
(print "while break: " n)
(var found nil)
(each x [3 8 11 14] (when (> x 10) (set found x) (break)))
(print "each break: " found)
# break in a loop leaves only the loop; break at function level returns from the function
(defn first-neg [xs] (var r :none) (each x xs (when (neg? x) (set r x) (break))) r)
(defn sign [x] (when (neg? x) (break :neg)) :non-neg)
(print "loop break in fn: " (first-neg [1 -2 3]) " " (first-neg [1 2]) ", fn break: " (sign -1) " " (sign 1))

# loop, seq, generate
(def pairs @[])
(loop [i :range [0 3] j :range [i 3] :when (not= i j)] (array/push pairs [i j]))
(printf "loop pairs: %q" pairs)
(printf "seq: %q" (seq [x :in [1 2 3 4 5] :when (odd? x)] (* x x)))
(printf "down: %q" (seq [i :down [5 0 2]] i))
(printf "while mod: %q" (seq [i :range [0 100] :while (< i 4)] i))
(printf "keys: %q" (sorted (seq [k :keys {:a 1 :b 2}] k)))
(var it 0)
(printf "iterate: %q" (seq [x :iterate (if (< it 3) (++ it))] x))
(def gen (generate [i :range [0 3]] (* i 100)))
(print "generate: " (resume gen) " " (resume gen) " " (resume gen))

# match
(defn shape [v]
  (match v
    [:point x y] (string "point " x "," y)
    {:name nm :age (a (> a 17))} (string nm " adult")
    {:name nm} (string nm " minor")
    [h & t] (string "tuple head " h " rest " (length t))
    (@ n) "equals n"
    _ "other"))
(print (shape [:point 1 2]) " | " (shape {:name "ann" :age 30}) " | "
       (shape {:name "bo" :age 9}) " | " (shape [7 8 9]) " | " (shape 5) " | " (shape "?"))

# prototypes
(def base @{:greet "hello" :kind "base"})
(def child (table/setproto @{:kind "child"} base))
(print "proto: " (child :greet) " " (child :kind) " " (= (table/getproto child) base))

# &keys and &named
(defn opts [x &keys {:scale s :offset o}] (+ (* x (or s 1)) (or o 0)))
(print "&keys: " (opts 2) " " (opts 2 :scale 10 :offset 1))
(defn named [&named a b] (string a "-" b))
(print "&named: " (named :b 2 :a 1))

# fiber error mask
(def f (fiber/new (fn [] (error "oops")) :e))
(print "fiber :e -> " (resume f) " status " (fiber/status f))
(print "coro: " (resume (coro (yield :hi))))

# safety: misuse is a catchable error, not a crash
(print "safe: " (try (array/push 5 1) ([e] "caught")) " " (try (length 5) ([e] "caught")) " " (describe (get 5 0)))

# numbers: integers beyond 2^53 become doubles, as in Janet
(print "big: " (* 9007199254740992 4) " " (= (+ 9007199254740992 1) 9007199254740992))
(print "floats: " (/ 1 3) " " 0.1 " " 1e-5 " " 1e21 " " 1e15 " " (- 0))

# macros see real collection values
(defmacro count-entries [s] (length s))
(print "macro struct arg: " (count-entries {:a 1 :b 2 :c 3}))

# pretty printing: multi-line %p, widths, depths, truncation, brackets, cycles, pp
(def data @{:name "janet" :tags ["fast" "small" "embeddable" "lisp"] :nested {:a [1 2 3] :b @{:deep (range 30)}} :count 42})
(printf "%p" data)
(printf "%40p" [1 2 3 {:k "v"}])
(printf "%p" [1 2 3 {:k "v"}])
(printf "%.2p" [1 [2 [3]]])
(printf "%p" (range 200))
(printf "%m" (range 200))
(printf "%q %q %q %q" '[a b] '(a b) [1 2] [])
(def cyc @[1]) (array/push cyc cyc) (printf "%q" cyc)
(pp {:z 1 :a 2})
(def obj (table/setproto @{:x 1} @{:_name "Point"}))
(printf "%q" obj)
