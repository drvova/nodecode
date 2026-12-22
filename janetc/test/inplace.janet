# The byte-sequence, peg, number and array functions that work in place on their arguments, on
# random inputs of every kind (string, buffer, keyword, symbol), starts and ends out of range
# included; then the same on a large buffer, where copying it for each call takes minutes.
(def rng (math/rng 5))
(defn r [n] (math/rng-int rng n))
(defn try* [f & args] (def [ok v] (protect (f ;args))) (if ok v (string "E:" v)))
(defn bytes [n k] (string/from-bytes ;(seq [i :range [0 n]] (+ 97 (r k)))))
(defn as [s] (case (r 4) 0 s 1 (buffer s) 2 (keyword s) (symbol s)))
(for i 0 45
  (def s (bytes (r 14) 3)) (def p (bytes (r 4) 3)) (def x (- (r 20) 5)) (def y (- (r 20) 5))
  (def S (as s)) (def P (as p))
  (pp [s p x y (type S) (type P)
    (try* string/find P S) (try* string/find P S x) (try* string/find-all P S) (try* string/find-all P S x)
    (try* string/has-prefix? P S) (try* string/has-suffix? P S)
    (try* string/split P S) (try* string/split P S x) (try* string/split P S x y)
    (try* string/replace P "XY" S) (try* string/replace-all P "" S) (try* string/replace-all P (fn [m] (string m m)) S x) (try* string/replace P :k S x)
    (try* string/trim S P) (try* string/triml S) (try* string/trimr S P) (try* string/ascii-upper S) (try* string/reverse S) (try* string/repeat S x)
    (try* string/slice S x) (try* string/slice S x y) (try* buffer/slice S x y) (try* slice S x y) (try* string/bytes S) (try* string/check-set P S)
    (try* buffer/blit (buffer s) S x y)  (try* buffer/blit (buffer "0123456789") S x y (r 9))
    (let [b (buffer s)] (try* buffer/blit b b x y))
    (try* string/join [s p S] P)])
  (def a (seq [i :range [0 (r 9)]] (r 100)))
  (pp [a (try* array/slice a x y) (try* tuple/slice (tuple ;a) x y) (try* array/insert (array/slice a) x 1 2 3) (try* array/remove (array/slice a) x)
       (try* array/remove (array/slice a) x y) (try* array/concat (array/slice a) a [1 2] 3 (array/slice a)) (let [b (array/slice a)] (array/concat b b)) (try* array/join @[] a [x y])
       (let [b (array/slice a)] (array/remove b 0 2) (put b 9 1) b)
       (reverse a) (reverse! (array/slice a)) (partition 2 a) (partition 3 s) (sorted a) (sort (array/slice a) >) (let [[q & w] a] w)]))
(def g1 (peg/compile '(any (+ (<- (set "ab")) (* "c" (line) (column) ($)) 1))))
(def pegs ['(<- (some "a")) '(* (any (if-not "b" 1)) ($)) '(to "b") '(* (<- (to "ab")) (<- (thru "c"))) '(+ "a" "b" (<- "c")) '(<- (between 1 3 (range "ab")))
  '(% (any (+ (/ "a" "X") (<- 1)))) '(group (any (* (<- 1) (line) (column)))) '(some (+ "a" "b")) '(* (<- 1 :x) (any 1) (backmatch :x))
  '(* (? "a") (-> :z)) '(sub (to "c") (any (<- "a"))) '(split "b" (<- (any 1))) '(* 2 (error)) '(if (look 1 "b") (<- 1)) '(not "a") '(any (* (not "c") (<- 1))) '(nth 1 (* (<- 1) (<- 1)))
  '(til "c" (<- (any 1))) '(* 0 -3 ($)) '(at-most 2 (<- (choice "a" "b" "c"))) '(repeat 2 (<- :a)) '(cmt (<- 1) ,|(= $ "a")) '(drop (<- 1)) '(* (constant 7) (lenprefix (/ (<- 1) 2) (<- 1)))])
(for i 0 14
  (def s (string (bytes (r 5) 3) (if (even? i) "\n" "") (bytes (r 8) 3))) (def S (as s)) (def x (- (r 10) 3))
  (each p [g1 ;pegs]
    (def p (if (= (type p) :tuple) (postwalk |(if (and (tuple? $) (= 'unquote (first $))) (eval (in $ 1)) $) p) p))
    (pp [s (type S) (try* peg/match p S) (try* peg/match p S x) (try* peg/find p S x) (try* peg/find-all p S) (try* peg/replace p "_" S) (try* peg/replace-all p (fn [m & c] (string "<" m ">" (length c))) S)])))
(pp (peg/match '(any (+ (number (* (? "-") :d+ (? (* "." :d+)))) (number :h+ 16) 1)) "12 -3.50 007 1234567890123456 99999999999999999999 zz ff -0 1e5"))
(def b @"aaaa")
(pp (peg/match ~(any (* (cmt (<- 1) ,(fn [c] (put b 3 98) c)) ($))) b))
(pp (peg/replace-all "a" (fn [m] (put b 2 99) "z") b))
(pp (protect (peg/match ~(any (/ 1 ,(fn [&] (buffer/push b "0123456789012345678901234567890123456789")))) b)))
# Exact on every platform, unlike a pow with a negative exponent.
(defn p10 [e] (if (< e 0) (/ 1 (math/pow 10 (- e))) (math/pow 10 e)))
(for i 0 60
  (def x (case (r 6) 0 (math/rng-uniform rng) 1 (* (math/rng-uniform rng) (p10 (- (r 30) 20))) 2 (/ (r 1000) (+ 1 (r 50))) 3 (- (p10 (- (r 30) 20))) 4 (* (- (r 200) 100) 0.125) (* (math/rng-uniform rng) (math/pow 2 (- (r 90) 60)))))
  (def q (r 20))
  (print x " " (string/format (string "%f|%." q "f|%e|%." q "e|%g|%." q "g|%#.3g|%10.3f|%-12.4g|%+d|%05d|%x|%s") x x x x x x x x x (r 1000) (r 1000) (r 1000) (string x)))
  (print (+ x 1) " " (- 1 x) " " (* x x) " " (/ x 3) " " (/ 7 x) " " (/ (r 100) (+ 1 (r 9))) " " (/ (- (r 9)) (- (r 9) 4)) " " (- x 0) " " (* 0 x) " " (math/floor x) " " (math/abs x) " " (math/round x) " " (< x 1) (> x (- x)) (<= 0 x) (>= x x)))
(each x [math/inf (- math/inf) -0.0 0 9.5 9.94 9.96 9.995 99.95 0.5 1.5 2.5 1e15 1e16 123456789012345678 1e22 1e23 0.49999999999999994 -0.5 -0.3 -2.5 4503599627370497.5]
  (print x " " (math/round x) " " (string/format "%.0e %.1e %.0f %.1f %.2g %g %e %.3f %.15g" x x x x x x x x x)))
(each x [5e-324 1.7976931348623157e308 1e300 2.5e-310] (print x " " (string/format "%.0e %.1e %.2g %g %e %.15g" x x x x x x)))
(each a [0 -0.0 1 -1 1.5 math/inf 9007199254740992 4503599627370497]
  (each b [0 -0.0 1 -1 1.5 math/inf 9007199254740992 -3]
    # A NaN prints with a sign on some platforms only.
    (pp (map |(if (and (number? $) (nan? $)) :nan $) [a b (+ a b) (- a b) (* a b) (/ a b) (% a b) (mod a b) (div a b) (+ a b a) (* a b b) (- a b b) (< a b) (<= a b) (> a b) (>= a b) (= a b) (max a b) (min a b) (compare a b)]))))
(pp (map |(string $) [0 -1 10 -10 999 1000 123456789012 -9007199254740992 9007199254740993]))
(each x [math/nan (- math/nan)] (pp [(< x 1) (>= x x) (= x x) (nan? (+ x 1)) (nan? (* 2 x)) (nan? (/ x 2)) (get @{1 2} x)]))
# Data called with one argument, and the errors of such calls and of missing methods.
(def t @{:a 1 [1 2] :tuple 1.5 :float 3 :three "s" :string})
(def obj (table/setproto @{:n 5} @{:get (fn [self &opt k] [(self :n) k]) :n 0 :z 7}))
(pp [(t :a) (t [1 2]) (t (/ 3 2)) (t 3) (t (- 3 -0.0)) (t "s") (t :none) (obj :z) (obj :n) (:get obj) (:get obj 1) ([5 6] 1) (@[5 6] 0) ({:k 1} :k) (:a t) (:n obj) ("abc" 1) (@"abc" 2)])
(each f [|(apply [1 2] [2]) |(@[1] -1) |(:none obj) |(:none 5) |((get @{:x 3} :x) 1) |("abc" 9) |([1 2] :a) |(apply t [:a :b]) |(:get nil) |(nil 1)]
  # An address differs from run to run.
  (pp (peg/replace-all '(* "0x" :h+) "ADDR" (string (try* f)))))
# Tuple, float and nested keys; what a table or struct holds after removals and re-insertions.
(def grid @{})
(for i 0 400 (put grid [(r 12) (r 12)] i) (when (= 0 (r 3)) (put grid [(r 12) (r 12)] nil)) (put grid (/ (r 9) 4) i) (put grid [(r 3) [(string (r 3))]] i))
(pp (sort (map |[(string/format "%q" $) (grid $)] (keys grid))))
(pp (length grid))
(pp (seq [i :range [0 12]] (def s (struct ;(mapcat |[(r 40) $] (range i)) :k [i] "s" i 0.5 1 [i 1] 2)) [s (= s (struct ;(kvs s))) (keys s) (compare s {:k [i]})]))
(pp (sort (seq [i :range [0 20]] (case (r 4) 0 (r 9) 1 (string (r 9)) 2 [(r 3) (r 3)] (keyword "k" (r 9))))))
# Quoted tuples, and an array changed by its own elements.
(pp (array/concat @[] '(1 2) '() 3))
(def l '(1 2 3 4))
(pp [(slice l 1) (tuple/slice l 1 -2) (array/slice l) (array/join @[] l) (reverse l) (let [[a & b] l] b) (partition 2 l) (take 2 l) (drop 1 l) (tuple/type (tuple/slice '[1 2 3] 1))])
(def own @[1 2 3])
(array/insert own 1 ;own) (pp own)
(array/concat own own own) (pp own)
(array/remove own 0 100) (pp own)
(array/push own 1) (pp own)
(array/remove own 0) (put own 3 1) (pp own)
# A megabyte buffer, read piece by piece: each call must cost its piece, not the buffer.
(def big (buffer/new-filled 2000000 97))
(def line (peg/compile '(* (<- (some :w)) "\n")))
(for i 0 20000 (put big (* i 100) 10))
(def t0 (os/clock))
(var sum 0)
(var at 1)
(for i 1 20000
  (def e (string/find "\n" big at))
  (+= sum (- e at) (length (string/slice big at e)) (length (buffer/slice big at e)) (length (first (peg/match line big at))) (if (string/has-prefix? "\na" big) 1 0))
  (buffer/push big "aaa")
  (set at (+ e 1)))
(print sum " " (length big))
(print (if (< (- (os/clock) t0) 20) "in time" "too slow"))
