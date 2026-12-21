# Minimised mismatches from the second fuzz/run.sh round (GEN_SET=2), against Janet 1.43.1.
(defn t [f] (printf "%q" (protect (f))))

# varfn defines a var, or rebinds the one that exists; a function taken before keeps the old one.
(varfn vf [x] (+ x 1))
(def g vf)
(defn h [] (vf 1))
(varfn vf [x] (* x 10))
(t |[(vf 2) (g 2) (h)])

# peg/find, find-all and replace try a match at each start before the end, never at the end.
(t |(peg/find ~-1 "aaaa"))
(t |(peg/find-all ~0 "a,b,,c"))
(t |(peg/find-all ~(position) "ab"))
(t |(peg/find-all "" ""))
(t |(peg/replace-all ~(any "ab") "_" "a"))
(t |(peg/replace-all ~(+ (position) (+ :h :d)) "_" "--3.5e2"))
(t |(peg/replace-all "" "-" "ab"))
(t |(peg/replace "" "-" ""))
# replace and replace-all take a start and extra arguments; text before the start is kept.
(t |(peg/replace-all "a" "X" "banana" 2))
(t |(peg/replace "a" "X" "banana" -3))
(t |(peg/replace-all ~(* "a" (argument 0)) (fn [m x] (string x)) "banana" 0 :q))
(t |(peg/find ~(* "n" (argument 0)) "banana" 1 :z))
(t |(peg/replace "zz" 5 "azzb"))
(t |(peg/replace-all "z" @"Q" "azzb"))

# sort is boot.janet's quicksort: equal keys land where Janet puts them.
(t |(sort-by (fn [x] (% x 3)) @[-4 -1 2]))
(t |(sorted-by math/abs @[1 -1]))
(t |(sort-by (fn [x] (% x 3)) @[3 0 6 1 4 7 2 5 8]))
(t |(sort @[5 3 1 4 1 5 9 2 6 5 3 5]))
(t |(sort @[1 :a "a" 'a nil [1] {} @[]] (fn [x y] (< x y))))
(t |(sorted [3 1 2] >))

# %j rejects keywords and symbols that would not read back.
(t |(string/format "%j" (keyword "x y")))
(t |(string/format "%j" (symbol "1a")))
(t |(string/format "%j" :ok/k))

# A macro's function carries its name, as defmacro's (fn name ...).
(t |(macex '(default a b c)))

# A loop :range or :down runs only when its step is above 0 (boot.janet for-var-template).
(t |(seq [i :range [-2 0 -1]] i))
(t |(seq [i :range [3 0 -1]] i))
(t |(seq [i :range [0 3 0]] i))
(t |(seq [i :down-to [0 3 -1]] i))
(def st -1)
(t |(seq [i :range [3 0 st]] i))
(def st2 2)
(t |(seq [i :range [0 5 st2]] i))
(t |(seq [i :down [5 0 st2]] i))
(t |(seq [i :range [0 2 0.5]] i))
(t |(seq [i :range [0 2 :x]] i))
