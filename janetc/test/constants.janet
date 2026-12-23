# Quoted tuples are constants; what a pattern, a printer or a program without eval keeps between
# calls must not go stale.
(defn q [] '(a (b c) 1)) (defn qq [] ~(a (b c) 1)) (defn br [] '[a b])
(defn same [f] (def x (f)) (def y (f)) [(= x y) (= (describe x) (describe y))])
(pp (same q)) (pp (same qq)) (pp (same br))
(tuple/setmap (q) 7 8) (pp (tuple/sourcemap (q)))
(tuple/setmap (qq) 7 8) (pp (tuple/sourcemap (qq)))
(pp (tuple/sourcemap (in (q) 1))) (pp (tuple/sourcemap (in (qq) 1)))
(pp (tuple/type (br)))
(def o @[]) (loop [i :range [0 2]] (array/push o '(x y))) (pp (= (describe (o 0)) (describe (o 1))))
(def o @[]) (loop [i :range [0 2]] (array/push o ~(x y))) (pp (= (describe (o 0)) (describe (o 1))))
(defn a [] '@[1]) (array/push (a) 2) (pp (a))
(defn a2 [] '(x @{:k 1})) (put (in (a2) 1) :z 2) (pp (length (in (a2) 1)))

# ---- patterns ----
(defn m [s] (peg/match ~(* (capture "a") (opt "b")) s)) (pp (m "ab")) (pp (m "b")) (pp (m "ac"))
(defn m2 [s] (peg/replace-all ~(+ "a" (set "xy")) "-" s)) (pp (m2 "aabx")) (pp (m2 "yy"))
(defn m3 [s] (peg/match ~(* (constant (p q)) (/ "a" (r s)) (/ '1 {"b" 5})) s))
(def c1 (m3 "ab")) (def c2 (m3 "ab")) (pp c1) (pp (= (describe (c1 0)) (describe (c2 0)))) (pp (= (describe (c1 1)) (describe (c2 1))))
(defn m4 [s x] (peg/match ~(* ,x '1) s)) (pp (m4 "ab" "a")) (pp (m4 "ab" "b")) (pp (m4 "bb" "b"))
(pp (protect ((fn [] (peg/match ~(* "a" (nosuch)) "a")))))
# A pattern changed between two matches is compiled again.
(def g @{:main "a"})
(pp (peg/match g "a")) (put g :main "b") (pp (peg/match g "a")) (pp (peg/match g "b"))
(def b @"x") (pp (peg/match b "x")) (buffer/push b "y") (pp (peg/match b "xz")) (pp (peg/match b "xy"))
(def t ~(* ,g "c")) (pp (peg/match t "bc")) (put g :main "d") (pp (peg/match t "bc")) (pp (peg/match t "dc"))
(def s {:main ~(some :x) :x @"k"}) (pp (peg/match s "k")) (buffer/clear (s :x)) (buffer/push (s :x) "l") (pp (peg/match s "k")) (pp (peg/match s "l"))

# ---- buffer/push-byte pushes each byte as it comes to it ----
(def b @"") (pp (protect (buffer/push-byte b 65 66 "x" 67))) (pp b)
(pp (protect (buffer/push-byte b 97 1.5))) (pp b) (pp (protect (buffer/push-byte b 98 nil))) (pp b)

# ---- core names looked up as the program runs ----
(defn look [k] (dyn k))
(pp (type (look 'print))) (pp (get (look 'when) :macro)) (pp (((look 'when) :value) 'a 'b)) (pp (get (look 'print) :value)) (pp (look :nothing))
(pp (type ((look 'eval) :value))) (pp (((look 'eval) :value) '(+ 1 2)))
(pp (dyn 'nosuch)) (pp (map dyn [:a 'nosuch])) (pp (in load-image-dict 'compile)) (pp (in make-image-dict print))
(pp (map dyn (map symbol ["make-entry" "make-table" "getkey"])))

# ---- tuples a macro of the program puts in its containers ----
(def arr @[]) (def tab @{:gone 1})
(defmacro note [n] (array/push arr ['a n [1 2]]) (put tab n [n n]) (put tab [n] @{:x [n]}) (put tab :gone nil) nil)
(note 1) (pp arr) (note 2) (pp arr) (pp tab) (pp (tab [2]))
(pp (= (describe (arr 0)) (describe (arr 0))))
# A quoted tuple as a key finds what an equal one put.
(def t @{'(1 2) 3 "ab" 4}) (pp (t [1 2])) (put t '(1 2) nil) (pp t)
