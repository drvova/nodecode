# Differential fuzzing: writes one Janet program of N small random cases to stdout.
# Usage: janet fuzz/gen.janet SEED N   (or run it through janetc; see fuzz/run.sh)
# Every case prints "## i" and then the printed value of its expression, or the error.
# Programs are deterministic: no addresses, no time, no hash-order-dependent output
# (tables and structs are printed through sorted pairs).

(def seed (scan-number (or (get (dyn :args) 1) "1")))
(def ncases (scan-number (or (get (dyn :args) 2) "50")))
# Template set: "1" the first round, "2" the second, anything else both.
(def tset (or (get (dyn :args) 3) "1"))
(def rng (math/rng seed))
(defn rint [n] (math/rng-int rng n))
(defn pick [xs] (in xs (rint (length xs))))
(defn chance [p] (< (math/rng-uniform rng) p))

(def num-lits
  ["0" "1" "-1" "2" "3" "7" "-7" "10" "255" "0.5" "-0.5" "-0.0" "0.0" "1.5" "-2.5" "3.7"
   "1e308" "-1e308" "1e-310" "5e-324" "9007199254740992" "9007199254740993" "-9007199254740992"
   "2147483647" "-2147483648" "4294967296" "0x10" "1e15" "1e16" "1e21" "123456789.125"
   "math/nan" "math/inf" "(- math/inf)" "math/pi" "math/int-max" "math/int-min" "0.1" "(/ 1 3)"])
(def str-lits
  [`""` `"a"` `"abc"` `"hello world"` `"a,b,,c"` `"  pad  "` `"ABCdef"` `"\n\t\0x"`
   `"\xff\x80"` `"aaa"` `"ab ab ab"` `"1 2 3"` `"x=1;y=2"` `"\u00e9t\u00e9"`])

# Bit operations take only in-range integers: Janet converts out-of-range doubles with a C
# cast (undefined behaviour) and its rhs error message prints a Janet value through %f.
(def bit-lits ["0" "1" "-1" "3" "7" "-7" "31" "255" "2147483647" "-2147483648" "65535"])

(var gen-num nil)
(var gen-str nil)
(var gen-arr nil)

(defn gen-num* [d]
  (if (or (<= d 0) (chance 0.3)) (pick num-lits)
    (let [a (gen-num (dec d)) b (gen-num (dec d))]
      (case (rint 22)
        0 (string "(+ " a " " b ")")
        1 (string "(- " a " " b ")")
        2 (string "(* " a " " b ")")
        3 (string "(/ " a " " b ")")
        4 (string "(% " a " " b ")")
        5 (string "(mod " a " " b ")")
        6 (string "(div " a " " b ")")
        7 (string "(" (pick ["math/floor" "math/ceil" "math/round" "math/trunc" "math/abs"
                             "math/sqrt" "math/exp" "math/log" "math/sin" "math/cbrt"
                             "math/log2" "math/log10" "inc" "dec" "-"]) " " a ")")
        8 (string "(" (pick ["band" "bor" "bxor" "blshift" "brshift" "brushift"]) " " (pick bit-lits) " " (pick ["0" "1" "3" "31"]) ")")
        9 (string "(" (pick ["min" "max"]) " " a " " b ")")
        10 (string "(math/pow " a " " b ")")
        11 (string "(length " (gen-str (dec d)) ")")
        12 (string "(if (" (pick ["<" ">" "<=" ">=" "=" "not="]) " " a " " b ") " a " " b ")")
        13 (string "(compare " a " " b ")")
        14 (string "(bnot " (pick bit-lits) ")")
        15 (string "(" (pick ["math/gcd" "math/lcm" "math/atan2" "math/hypot"]) " " a " " b ")")
        16 (string "(sum " (gen-arr (dec d)) ")")
        17 (string "(cmp " a " " b ")")
        18 (string "(" (pick ["int?" "nat?" "nan?" "zero?" "pos?" "neg?" "odd?" "even?" "number?"]) " " a ")")
        19 (string "(scan-number (string " a "))")
        20 (string "(string " a ")")
        21 (string "(+ " a " " b " " (pick num-lits) ")")))))

(defn gen-str* [d]
  (if (or (<= d 0) (chance 0.3)) (pick str-lits)
    (let [a (gen-str (dec d)) b (gen-str (dec d)) n (pick ["0" "1" "2" "-1" "-2" "3" "10" "1.5"])]
      (case (rint 22)
        0 (string "(string " a " " b ")")
        1 (string "(string/slice " a " " n ")")
        2 (string "(string/slice " a " " n " " (pick ["-1" "2" "0" "5"]) ")")
        3 (string "(" (pick ["string/ascii-upper" "string/ascii-lower" "string/reverse"
                             "string/trim" "string/triml" "string/trimr"]) " " a ")")
        4 (string "(string/repeat " a " " (pick ["0" "1" "3"]) ")")
        5 (string "(string/replace-all " (pick [`"a"` `"b"` `" "`]) " " (pick [`"X"` `""` `"yy"`]) " " a ")")
        6 (string "(string/join (string/split " (pick [`","` `" "` `"a"`]) " " a ") " (pick [`"|"` `""`]) ")")
        7 (string "(string/format " (pick [`"%d"` `"%x"` `"%X"` `"%o"` `"%5.2f"` `"%.3e"` `"%g"` `"%a"`
                                            `"%s"` `"%q"` `"%j"` `"%c"` `"%-6d|"` `"%+d"` `"%08.3f"`
                                            `"%.0f"` `"%.17g"` `"%i"` `"%p"` `"%m"` `"%t"`])
                   " " (if (chance 0.7) (gen-num (dec d)) a) ")")
        8 (string "(string " (gen-num (dec d)) ")")
        9 (string "(describe " (gen-num (dec d)) ")")
        10 (string "(string (buffer/push-string (buffer " a ") " b "))")
        11 (string "(string/from-bytes ;(string/bytes " a "))")
        12 (string "(string (string/find " (pick [`"a"` `"b"` `" "` `""`]) " " a "))")
        13 (string "(string/format \"%q\" (string/split " (pick [`","` `" "` `"a"`]) " " a "))")
        14 (string "(string (buffer/slice (buffer " a ") " n "))")
        15 (string "(string/format \"%j\" " (gen-arr (dec d)) ")")
        16 (string "(string/format \"%q\" " (gen-arr (dec d)) ")")
        17 (string "(string (string/has-prefix? " a " " b ") (string/has-suffix? " a " " b "))")
        18 (string "(string/format \"%.20s|%-8s|%8s\" " a " " a " " b ")")
        19 (string "(string (string/check-set \"abc \" " a "))")
        20 (string "(string/format \"%M\" " (gen-num (dec d)) ")")
        21 (string "(string (buffer/push (buffer " a ") " (pick ["65" "0" "255" "256" "-1"]) " " b "))")))))

(defn gen-arr* [d]
  (if (or (<= d 0) (chance 0.25))
    (string "@[" (string/join (seq [_ :range [0 (rint 5)]] (gen-num 1)) " ") "]")
    (let [a (gen-arr (dec d)) n (pick ["0" "1" "2" "-1" "-2" "3" "10"])]
      (case (rint 22)
        0 (string "(array/concat @[] " a " " (gen-arr (dec d)) ")")
        1 (string "(array/slice " a " " n ")")
        2 (string "(reverse " a ")")
        3 (string "(sort (filter (fn [x] (not (nan? x))) " a "))")
        4 (string "(distinct " a ")")
        5 (string "(map " (pick ["inc" "-" "math/abs" "(fn [x] (* x x))" "string"]) " " a ")")
        6 (string "(filter " (pick ["pos?" "neg?" "zero?" "(fn [x] (> x 1))"]) " " a ")")
        7 (string "(take " n " " a ")")
        8 (string "(drop " n " " a ")")
        9 (string "(array/push " a " " (gen-num (dec d)) ")")
        10 (string "(array/insert " a " " n " 99)")
        11 (string "(array/remove " a " " n ")")
        12 (string "(interleave " a " " (gen-arr (dec d)) ")")
        13 (string "(flatten @[" a " [" (gen-num (dec d)) " " a "]])")
        14 (string "(partition " (pick ["1" "2" "3"]) " " a ")")
        15 (string "(accumulate + 0 " a ")")
        16 (string "(array ;(range " (pick ["0" "3" "-2"]) " " (pick ["5" "0" "-1"]) " " (pick ["1" "2" "-1"]) "))")
        17 (string "(seq [x :in " a " :when (number? x)] (* 2 x))")
        18 (string "(array/fill (array/new-filled " (pick ["0" "2" "3"]) " 1) " (gen-num (dec d)) ")")
        19 (string "(sorted (filter (fn [x] (not (nan? x))) " a ") " (pick ["<" ">"]) ")")
        20 (string "(array ;(tuple/slice (tuple ;" a ") " n "))")
        21 (string "(keep (fn [x] (if (> x 0) (* x 10))) " a ")")))))

(set gen-num gen-num*)
(set gen-str gen-str*)
(set gen-arr gen-arr*)

(defn gen-key [] (pick [":a" ":b" ":c" "1" "2" `"s"` "'x"]))
(defn gen-dict-lit [open]
  (string open (string/join (seq [_ :range [0 (rint 4)]] (string (gen-key) " " (gen-num 1))) " ") "}"))

(defn gen-coll []
  (let [t (gen-dict-lit "@{") s (gen-dict-lit "{")]
    (case (rint 14)
      0 (string "(let [t " t "] (put t " (gen-key) " " (gen-num 1) ") t)")
      1 (string "(merge " t " " s ")")
      2 (string "(get " s " " (gen-key) " :dflt)")
      3 (string "(length " t ")")
      4 (string "(= " s " " s ")")
      5 (string "(struct ;(kvs " t "))")
      6 (string "(table/to-struct " t ")")
      7 (string "(let [t " t "] (put t " (gen-key) " nil) t)")
      8 (string "(in " (gen-arr 1) " " (pick ["0" "1" "-1" "5"]) ")")
      9 (string "(get-in @{:a {:b [1 2 3]}} [" (pick [":a" ":z"]) " :b " (pick ["0" "2" "3"]) "])")
      10 (string "(let [p " s " t (table/setproto @{:own 1} p)] [(get t " (gen-key) ") (table/rawget t " (gen-key) ")])")
      11 (string "(freeze @[" (gen-arr 1) " " t "])")
      12 (string "(update " t " " (gen-key) " (fn [x] (if x (+ x 1) 0)))")
      13 (string "(frequencies " (gen-arr 1) ")"))))

(defn gen-destructure []
  (case (rint 6)
    0 (string "(let [[a b & r] " (gen-arr 1) "] [a b r])")
    1 (string "(let [{:a a :b b} " (gen-dict-lit "{") "] [a b])")
    2 (string "(let [[a [b c] d] [" (gen-num 1) " " (gen-arr 0) " " (gen-num 0) "]] [a b c d])")
    3 (string "(defn f [x &opt y z] [x y z]) (f " (string/join (seq [_ :range [0 (inc (rint 3))]] (gen-num 0)) " ") ")")
    4 (string "(defn f [& xs] (length xs)) (f " (string/join (seq [_ :range [0 (rint 4)]] (gen-num 0)) " ") ")")
    5 (string "(defn f [a &named k j] [a k j]) (f 1 " (pick [":k 2" ":j 3 :k 4" ""]) ")")))

(defn gen-closure []
  (case (rint 5)
    0 (string "(defn mk [n] (fn [x] (+ x n))) (map (mk " (gen-num 0) ") " (gen-arr 0) ")")
    1 (string "(var c 0) (def inc! (fn [] (++ c) c)) (inc!) (inc!) [(inc!) c]")
    2 (string "(def fs (seq [i :range [0 3]] (fn [] i))) (map (fn [f] (f)) fs)")
    3 (string "(defn compose2 [f g] (fn [x] (f (g x)))) ((compose2 inc (fn [x] (* 2 x))) " (gen-num 1) ")")
    4 (string "(var acc @[]) (loop [i :range [0 " (pick ["0" "3" "5"]) "]] (array/push acc (fn [] (* i i)))) (map (fn [f] (f)) acc)")))

(defn gen-fiber []
  (case (rint 8)
    0 (string "(def f (fiber/new (fn [] (yield 1) (yield " (gen-num 1) ") 3))) [(resume f) (resume f) (resume f) (fiber/status f)]")
    1 (string "(def f (coro (each x " (gen-arr 1) " (yield (* 2 x))))) (seq [x :iterate (resume f) :until (= (fiber/status f) :dead)] x)")
    2 (string "(def f (fiber/new (fn [] (error " (pick [":boom" `"bad"` "42" "[1 2]"]) ")) :e)) [(resume f) (fiber/status f)]")
    3 (string "(protect (error " (pick [":k" `"msg"` "nil" "(/ 1 0)"]) "))")
    4 (string "(try (+ 1 " (pick [`"a"` "nil" ":x" "[]"]) ") ([e] (string \"caught: \" e)))")
    5 (string "(def f (fiber/new (fn [x] (def y (yield (+ x 1))) (* y 2)))) [(resume f 10) (resume f 5) (fiber/status f)]")
    6 (string "(generate [x :in " (gen-arr 1) " :when (pos? x)] x)")
    7 (string "(defer (print \"deferred\") (protect (error :inner)))")))

(defn gen-peg-pat [d]
  (if (or (<= d 0) (chance 0.3))
    (pick [":d" ":a" ":w" ":s" ":h" "1" "2" "-1" `"ab"` `"a"` `(set "ab ")` `(range "az")` `"x"` "0"])
    (let [a (gen-peg-pat (dec d)) b (gen-peg-pat (dec d))]
      (case (rint 16)
        0 (string "(* " a " " b ")")
        1 (string "(+ " a " " b ")")
        2 (string "(any " a ")")
        3 (string "(some " a ")")
        4 (string "(capture " a ")")
        5 (string "(between 1 3 " a ")")
        6 (string "(not " a ")")
        7 (string "(look 0 " a ")")
        8 (string "(opt " a ")")
        9 (string "(number (some :d))")
        10 (string "(replace (capture " a ") ,string/ascii-upper)")
        11 (string "(group (any (capture " a ")))")
        12 (string "(position)")
        13 (string "(to " a ")")
        14 (string "(thru " a ")")
        15 (string "(cmt (capture " a ") ,(fn [x] (> (length x) 1)))")))))

(defn gen-peg []
  (string "(peg/match ~" (gen-peg-pat 3) " " (pick [;str-lits `"12ab 34"` `"aab"` `"x1y22"`])
          (if (chance 0.3) (string " " (pick ["1" "2" "-1"])) "") ")"))

(defn gen-misc []
  (case (rint 8)
    0 (string "(string/format \"%q\" (" (pick ["string/bytes" "string/ascii-upper"]) " " (gen-str 2) "))")
    1 (string "(match " (gen-arr 1) " [a b] (+ a b) [a] a _ :none)")
    2 (string "(case " (gen-num 1) " 0 :zero 1 :one -0.0 :negzero :other)")
    3 (string "(let [b @\"\"] (xprin b " (gen-num 1) " " (gen-str 1) ") (string b))")
    4 (string "(string/format \"%q\" (parse " (pick [`"(1 2)"` `"[a :b]"` `"@{:a 1}"` `"1e3"` `"0x1p4"` `"-0"` `"\"s\""`]) "))")
    5 (string "(hash 1)")
    6 (string "(tuple/type " (pick ["[1 2]" "'(1 2)"]) ")")
    7 (string "(type " (pick [(gen-num 1) (gen-str 1) (gen-arr 0) "{}" "@{}" "print" ":k" "'s"]) ")")))

(defn gen-buf []
  (let [s (gen-str 1) b (string "(buffer " s ")")]
    (case (rint 12)
      0 (string "(let [b " b "] (buffer/push-word b " (pick ["0" "1" "-1" "65535" "4294967295"]) ") b)")
      1 (string "(let [b " b "] (buffer/push-byte b " (pick ["65" "255" "0"]) ") (buffer/popn b " (pick ["0" "1" "3"]) ") b)")
      2 (string "(let [b (buffer/new-filled " (pick ["0" "3" "5"]) " " (pick ["65" "0" "255"]) ")] (buffer/bit-set b " (pick ["0" "3" "9"]) ") b)")
      3 (string "(string/split " (pick [`","` `" "` `"ab"`]) " " s " " (pick ["0" "1" "2"]) " " (pick ["1" "2" "-1"]) ")")
      4 (string "(string/find-all " (pick [`"a"` `"ab"` `" "`]) " " s ")")
      5 (string "(string/replace " (pick [`"a"` `"b"` `","`]) " " (pick [`"Z"` `""`]) " " s ")")
      6 (string "(buffer/blit (buffer " s ") " (gen-str 1) " " (pick ["0" "1" "-1"]) ")")
      7 (string "(let [b " b "] (buffer/clear b) [(length b) b])")
      8 (string "(string/format \"%q %q %q\" " (pick [":kw" "'sym" `@"buf"` "true" "nil"]) " " s " " b ")")
      9 (string "(buffer/format @\"x\" \"%d-%s\" " (pick bit-lits) " " s ")")
      10 (string "(string/bytes " s ")")
      11 (string "(string/has-prefix? " (pick [`"a"` `""` `"ab"`]) " " s ")"))))

(defn gen-err []
  (case (rint 9)
    0 (string "(try (error " (pick ["{:a 1}" "@[1]" "nil" ":kw" "3.5" `@"buf"`]) ") ([e] [:caught e]))")
    1 (string "(let [f (fiber/new (fn [] (error :x)) :e)] (resume f) [(fiber/status f) (fiber/last-value f)])")
    2 (string "(let [[ok v] (protect (" (pick ["get" "in" "slice" "string/slice" "array/remove"]) " " (gen-arr 0) " " (pick ["5" "-9" ":k" "nil"]) "))] [ok v])")
    3 (string "(try (do (assert " (pick ["false" "nil" "1"]) " \"assert msg\") :ok) ([e] e))")
    4 (string "(let [f (fiber/new (fn [] (yield 1) (error :late)) :ye)] [(resume f) (resume f) (fiber/status f)])")
    5 (string "(try (errorf \"code %d: %s\" " (pick bit-lits) " " (gen-str 1) ") ([e] e))")
    6 (string "(let [f (fiber/new (fn [] (signal :user2 :payload)) :2)] [(resume f) (fiber/status f)])")
    7 (string "(try (in " (pick ["[1 2]" "@[1]" `"ab"` "{:a 1}"]) " " (pick ["2" "-1" ":b" "0.5"]) ") ([e] e))")
    8 (string "(try (resume (fiber/new (fn [x y] x)) 1) ([e] e))")))

# Macros janetc implements as specials (and, or, ++, +=, case, loop, seq, ...) have no
# run-time macro for macex, and gensym names differ, so macex sees only prelude macros
# that make no gensyms.
# Round-two templates: macros, loop verbs, match, vars, pegs on random inputs, marshal,
# sorting and grouping, keywords and symbols, int/s64 and int/u64, math, prototypes, errors.
(defn gen-smallarr [] (string "@[" (string/join (seq [_ :range [0 (rint 6)]] (pick ["0" "1" "2" "3" "-1" "5" "2.5" "7" "-4"])) " ") "]"))
(defn gen-anyval []
  (pick ["1" "-2" "2.5" ":k" "'s" `"str"` `@"buf"` "[1 2]" "@[3 4]" "{:a 1}" "@{:b 2}" "nil" "true" "false" "math/inf" "-0.0"
         "(int/s64 5)" "(int/u64 7)" "[]" "@[]" "{}" "[:x [1 [2]]]"]))

(defn gen-macro []
  (case (rint 16)
    0 (string "TOP(defmacro m@N@ [x] ~(+ ,x ,x))@@(m@N@ " (gen-num 1) ")")
    1 (string "(let [x " (gen-num 0) " xs " (gen-smallarr) "] ~(a ,x ,;xs b))")
    2 (string "TOP(defmacro sw@N@ [a b] ~(let [t ,a] (set ,a ,b) (set ,b t)))@@(var p 1) (var q " (gen-num 0) ") (sw@N@ p q) [p q]")
    3 (string "~(1 ,(+ 1 2) [,;" (gen-smallarr) "] {:k ,(string \"v\")} @[,(inc 1)])")
    4 (string "(macex '(" (pick ["when" "unless" "if-not" "->" "->>" "default"]) " a b c))")
    5 (string "(-> " (gen-num 0) " (+ 1) (* 2) " (pick ["(- 3)" "string" "inc"]) ")")
    6 (string "(->> " (gen-smallarr) " (map inc) (filter odd?) " (pick ["(reduce + 0)" "length" "reverse"]) ")")
    7 (string "TOP(defmacro cnt@N@ [& xs] (length xs))@@(cnt@N@ " (string/join (seq [_ :range [0 (rint 5)]] (gen-anyval)) " ") ")")
    8 (string "(as-> " (gen-num 0) " x (* x 2) (+ x 1) [x x])")
    9 (string "(let [g (gensym)] (symbol? g))")
    10 (string "(macex1 '(" (pick ["when" "if-not" "->" "forever"]) " [x 1] x))")
    11 (string "(eval ~(+ 1 ,(* 2 " (gen-num 0) ")))")
    # Code built with tuple: a run-time tuple is a paren tuple, so a call.
    12 (string "TOP(defmacro tp@N@ [a b] (tuple '" (pick ["+" "*" "max" "array" "tuple"]) " a b))@@(tp@N@ " (gen-num 0) " " (gen-num 0) ")")
    13 (string "TOP(defmacro tf@N@ [x] (tuple (tuple 'fn " (pick ["['y]" "(tuple 'y)" "'[y]"]) " (tuple '* 'y 2)) x))@@(tf@N@ " (gen-num 0) ")")
    14 (string "TOP(defmacro tl@N@ [v] (tuple 'let " (pick ["(tuple 'z v)" "['z v]"]) " (tuple 'array 'z [(quote quote) 'z])))@@(tl@N@ " (gen-anyval) ")")
    15 (string "TOP(defmacro tt@N@ [x] (tuple/type x))@@[(tt@N@ [1]) (tt@N@ (1 2)) (tuple/type '[a]) (tuple/type (tuple 1)) (eval (tuple '+ 1 " (gen-num 0) "))]")))

(defn gen-loop []
  (def a (gen-smallarr))
  (case (rint 14)
    0 (string "(seq [x :in " a " :when (> x 0)] (* x 2))")
    1 (string "(seq [i :range [" (pick ["0" "1" "-2"]) " " (pick ["4" "0" "6"]) (pick ["" " 2" " -1"]) "]] i)")
    2 (string "(seq [i :down [" (pick ["5" "0" "3"]) " " (pick ["0" "-2" "1"]) "]] i)")
    3 (string "(seq [x :in " a " :while (< x 3)] x)")
    4 (string "(seq [x :in " a " :until (> x 2)] x)")
    5 (string "(seq [x :in " a " y :range [0 2]] [x y])")
    6 (string "(seq [[k v] :pairs {:a 1} :let [w (* v 10)]] [k w])")
    7 (string "(seq [i :range-to [0 " (pick ["3" "0" "-1"]) "]] i)")
    8 (string "(seq [i :down-to [" (pick ["3" "0"]) " 0]] i)")
    9 (string "(let [acc @[]] (loop [x :in " a " :after (array/push acc :a) :before (array/push acc :b)] (array/push acc x)) acc)")
    10 (string "(seq [k :keys [5 6 7]] k)")
    11 (string "(seq [x :in " a " :unless (odd? x)] x)")
    12 (string "(let [f (generate [x :in " a " :when (number? x)] (* x x))] (seq [v :in f] v))")
    13 (string "(seq [[i x] :in (pairs " a ") :repeat 2] [i x])")))

(defn gen-match []
  (def v (pick ["[1 2]" "[1 2 3]" "@[1]" "{:a 1 :b 2}" "@{:a 5}" ":k" "3" "nil" "[:x 9]" "[[1 2] 3]" `"s"` "[]"]))
  (case (rint 6)
    0 (string "(match " v " [a b] [:two a b] [a] [:one a] _ :other)")
    1 (string "(match " v " {:a a :b b} [a b] {:a a} a x [:x x])")
    2 (string "(match " v " [:x n] n (@ 3) :three nil :nil _ :none)")
    3 (string "(match " v " [[a b] c] (+ a b c) [a & r] [a r] :k :kw)")
    4 (string "(match " v " (x (number? x)) (* 2 x) (x (indexed? x)) (length x) _ :no)")
    5 (string "(match " v " [_ _] :pair \"s\" :str (x (dictionary? x)) :dict)")))

# Values that read the variables w and u or change them, u through a function too: Janet reads
# a variable's slot when the operation that takes it runs, after the other operands.
(var slot-u "u")   # its name; a top-level one has the case number
(defn gen-slot [d]
  (def s (fn [] (gen-slot (dec d))))
  (if (or (<= d 0) (chance 0.4))
    (pick ["w" slot-u "w" slot-u "1" (string "(i" slot-u ")") "(++ w)" (string "(++ " slot-u ")")
           "(set w 5)" (string "(set " slot-u " 7)")])
    (case (rint 14)
      0 (string "(+ " (s) " " (s) ")")
      1 (string "(- " (s) " " (s) " " (s) ")")
      2 (string "(< " (s) " " (s) ")")
      3 (string "[" (s) " " (s) " " (s) "]")
      4 (string "@[" (s) " " (s) "]")
      5 (string "(do " (s) " " (s) ")")
      6 (string "(let [y " (s) "] " (pick ["y" (s)]) ")")
      7 (string "(if " (pick ["true" "nil" (s)]) " " (s) " " (s) ")")
      8 (string "~(," (s) " (a ," (s) ") ," (s) ")")
      9 (string "~[," (s) " ,;[" (s) " " (s) "] ," (s) "]")
      10 (string "(string " (s) " " (s) ")")
      11 (string "(tuple " (s) " ;[" (s) " " (s) "] " (s) ")")
      12 (string "(" (pick ["and" "or" "max"]) " " (s) " " (s) ")")
      # Not an operation of three operands: Janet makes those in the variable's own register, so
      # (set w (- 10 w w)) is 0 there.
      13 (string "(set " (pick ["w" slot-u]) " " (gen-slot 0) ")"))))

(defn gen-varfn []
  (case (rint 10)
    # varfn redefines a top-level binding, so this case is split: "TOP" forms run at top level
    # before the case, "@@" separates them from the expression; @N@ becomes the case number.
    0 (string "TOP(varfn vf@N@ [x] (+ x 1)) (def g@N@ vf@N@) (varfn vf@N@ [x] (* x " (pick ["10" "-1" "x"]) "))@@[(vf@N@ 2) (g@N@ 2)]")
    1 (string "(var v " (gen-num 0) ") (set v (+ v 1)) (++ v) (-- v) (+= v 3) (*= v 2) v")
    2 (string "(def t @{:a 1}) (set (t :a) 5) (set (t :b) " (gen-num 0) ") (show t)")
    3 (string "(def a @[1 2 3]) (set (a 1) :x) a")
    4 (string "(var x 1) (def f (fn [] (set x (* x 3)))) (f) (f) x")
    5 (string "(var l @[]) (for i 0 3 (set l (array/push l i))) l")
    6 (string "(var s \"\") (each c " (gen-str 1) " (set s (string s (string/from-bytes c) \".\"))) s")
    7 (string "(do (var z 0) (while (< z " (pick ["3" "0" "10"]) ") (++ z)) z)")
    8 (string "(var w 1) (var u 2) (def iu (fn [] (++ u))) [" (gen-slot 2) " " (gen-slot 2) " " (gen-slot 2) " w u]")
    9 (do
        (set slot-u "u@N@")
        (def c (string "TOP(var u@N@ 2) (defn iu@N@ [] (++ u@N@))@@(var w 1) [" (gen-slot 2) " " (gen-slot 2) " w u@N@]"))
        (set slot-u "u")
        c)))

(def peg-inputs [`""` `"a"` `"abc"` `"12ab 34"` `"aab"` `"x1y22"` `"  hi  "` `"a,b,,c"` `"0x1f"` `"--3.5e2"` `"ABCdef"` `"\n\t"` `"aaaa"`])
(defn gen-strpeg []
  (def s (pick peg-inputs))
  (def p (gen-peg-pat 2))
  (case (rint 10)
    0 (string "(peg/find ~" p " " s ")")
    1 (string "(peg/find-all ~" p " " s ")")
    2 (string "(peg/replace ~" p " \"<>\" " s ")")
    3 (string "(peg/replace-all ~" p " \"_\" " s ")")
    4 (string "(peg/match ~(any (+ (capture " p ") 1)) " s ")")
    5 (string "(peg/match ~(sub (capture (some :w)) (capture " p ")) " s ")")
    6 (string "(peg/match ~(split \",\" (capture (any 1))) " s ")")
    7 (string "(peg/match ~(* (constant :c) (argument 0) (line) (column) (capture " p ")) " s " 0 :arg)")
    8 (string "(peg/match ~(accumulate (any (+ (capture :d) (replace :a \"#\") 1))) " s ")")
    9 (string "(string/" (pick ["find" "find-all" "split"]) " " (pick [`"a"` `"ab"` `","` `" "`]) " " s ")")))

(defn gen-marshal []
  (string "(let [v " (pick ["1" "-2.5" "math/inf" ":kw" "'sym" `"str"` `@"buf"` "[1 [2 3]]" "@[1 @[2]]" "{:a 1 :b [2]}" "@{:t 1}"
                              "nil" "true" "(int/s64 -9)" "(int/u64 \"18446744073709551615\")" "9007199254740993" "-0.0" "(range 5)"
                              "(table/setproto @{:a 1} @{:b 2})" "{1 2 3 4}" "[]" "(string/repeat \"x\" 300)"])
       "] (def u (unmarshal (marshal v))) [(type u) (deep= u v) (show u)"
       (pick ["" " (if (table? u) (show (table/getproto u)))"]) "])"))

(defn gen-sort []
  (def a (gen-smallarr))
  (case (rint 12)
    0 (string "(sort " a ")")
    1 (string "(sort " a " >)")
    2 (string "(sort-by - " a ")")
    3 (string "(sort-by (fn [x] (% x 3)) " a ")")
    4 (string "(sorted-by math/abs " a ")")
    5 (string "(frequencies " a ")")
    6 (string "(group-by odd? " a ")")
    7 (string "(partition " (pick ["1" "2" "3" "7"]) " " a ")")
    8 (string "(partition-by odd? " a ")")
    9 (string "(sort @[" (pick [":b :a :c" `"b" "a" "ab"` "[2 1] [1 2] [1]" "'b 'a" "nil true false 1 :a"]) "])")
    10 (string "(sort " (pick [`@["b" "a"]` "@[3 1 2]" "@[1 :a \"a\" 'a nil [1] {} @[]]"]) " (fn [x y] (< x y)))")
    11 (string "(let [t (group-by (fn [x] (if (> x 1) :big :small)) " a ")] [(get t :big) (get t :small)])")))

(defn gen-kwsym []
  (def k (pick [":a" ":abc" "(keyword \"\")" ":a/b" ":1" "(keyword \"x y\")"]))
  (def s (pick ["'a" "'abc" "'a/b" "(symbol \"\")" "(symbol 1 2)"]))
  (case (rint 10)
    0 (string "(keyword " (pick [`"x"` "'s" ":k" "1" `"a" "b"`]) ")")
    1 (string "(symbol " (pick [`"x"` "'s" ":k" "1" `"a" "b"`]) ")")
    2 (string "(string " k " " s ")")
    3 (string "[(keyword? " k ") (symbol? " s ") (keyword? " s ")]")
    4 (string "(compare " k " " (pick [":a" ":b" "'a" `"a"`]) ")")
    5 (string "(length " k ")")
    6 (string "(keyword/slice " k " " (pick ["0" "1" "-2"]) ")")
    7 (string "(symbol/slice " s " " (pick ["0" "1" "-2"]) ")")
    8 (string "(string/format \"%q %s %j\" " k " " s " " k ")")
    9 (string "(get {:a 1 'a 2 \"a\" 3} " (pick [":a" "'a" `"a"` "(keyword 'a)" "(symbol :a)"]) ")")))

(def i64-lits ["0" "1" "-1" "7" "-7" "100" "2147483647" "-9" "(int/s64 \"9223372036854775807\")" "(int/s64 \"-9223372036854775808\")" "(int/s64 3)" "(int/u64 5)" "(int/u64 \"18446744073709551615\")" "2.5" "1e300"])
(defn gen-intty []
  (def ctor (pick ["int/s64" "int/u64"]))
  (def a (string "(" ctor " " (pick ["0" "1" "3" "17" "100" "255" "2147483647" `"123456789012"` "1000000"]) ")"))
  (def b (pick i64-lits))
  (case (rint 12)
    0 (string "(" (pick ["+" "-" "*" "/" "%" "mod" "div"]) " " a " " b ")")
    1 (string "(" (pick ["+" "-" "*" "/" "%" "mod"]) " " b " " a ")")
    # janet_compare orders an s64 and a u64 by their type objects' addresses, so the
    # comparisons mix a box only with numbers and boxes of its own type.
    2 (string "(" (pick ["<" ">" "=" "<=" "compare" "cmp" "not=" "deep="]) " " a " "
              (pick ["0" "-1" "7" "2.5" "1e300" "2147483647" (string "(" ctor " 3)") (string "(" ctor " \"100\")")]) ")")
    3 (string "(" (pick ["band" "bor" "bxor"]) " " a " " (pick ["(int/s64 3)" "(int/u64 6)" "5"]) ")")
    4 (string "(" (pick ["blshift" "brshift" "brushift"]) " " a " " (pick ["0" "1" "3" "63"]) ")")
    5 (string "(int/to-number " a ")")
    6 (string "(string " a " " (pick ["(int/s64 -1)" "(int/u64 0)"]) ")")
    7 (string "[(type " a ") (int? " a ") (number? " a ")]")
    8 (string "(int/to-bytes " a ")")
    9 (string "(" ctor " " (pick [`"0x10"` `"-5"` `"1_000"` "-1" "1.5" "1e19" `"abc"` "math/inf" `"18446744073709551616"`]) ")")
    10 (string "(math/abs " a ")")
    11 (string "(- " a ")")))

(defn gen-math []
  (def a (pick num-lits))
  (def b (pick num-lits))
  (case (rint 8)
    0 (string "(" (pick ["math/floor" "math/ceil" "math/round" "math/trunc" "math/abs"
                         "math/exp2" "math/log1p" "math/expm1" "math/tanh" "math/asinh" "math/acos" "math/erf" "math/gamma"]) " " a ")")
    1 (string "(" (pick ["math/pow" "math/atan2" "math/hypot" "math/next" "math/gcd" "math/lcm" "math/log"]) " " a " " b ")")
    2 (string "(string/format \"%.10g\" (" (pick ["math/sin" "math/cos" "math/tan" "math/log" "math/sqrt" "math/cbrt"]) " " a "))")
    3 (string "[(math/round " a ") (math/floor " a ") (math/ceil " a ") (math/trunc " a ")]")
    4 (string "(" (pick ["min" "max"]) " " a " " b ")")
    5 (string "(" (pick ["mean" "product" "sum"]) " " (gen-smallarr) ")")
    6 (string "(" (pick ["int?" "nat?"]) " " a ")")
    7 (string "(" (pick ["even?" "odd?" "pos?" "neg?"]) " " a ")")))

(defn gen-proto []
  (case (rint 8)
    0 (string "(def p @{:a 1 :b 2}) (def t (table/setproto @{:b 3} p)) [(t :a) (t :b) (get t :c) (table/rawget t :a) (length t)]")
    1 (string "(def t (table/setproto @{} @{:x 1})) (put t :x 2) [(t :x) (show (table/getproto t))]")
    2 (string "(def t (table/setproto @{:a nil} @{:a 5})) [(t :a) (keys t)]")
    3 (string "(def t (struct/with-proto {:z 9} :a 1)) [(t :a) (t :z) (show (struct/getproto t)) (show (struct/to-table t))]")
    4 (string "(def c @{:f (fn [self x] (+ x (self :n)))}) (def o (table/setproto @{:n " (gen-num 0) "} c)) (:f o 1)")
    5 (string "(def t (table/setproto @{:a 1} @{:b 2})) [(show (table/to-struct t)) (show (table/proto-flatten t))]")
    6 (string "(def t (table/setproto @{} @{:a 1})) [(in t :a) (get-in t [:a]) (has-key? t :a) (show (merge t))]")
    7 (string "(def p (table/setproto @{:m 1} @{:n 2})) (def t (table/setproto @{} p)) [(t :m) (t :n) (show (table/clone t))]")))

(defn gen-errnest []
  (def ev (pick [":k" `"msg"` "42" "nil" "[1 2]" "@{:a 1}" "(/ 1 0)" "(int/s64 3)"]))
  (case (rint 10)
    0 (string "(protect (protect (error " ev ")))")
    1 (string "(try (try (error " ev ") ([e] (error [:wrapped e]))) ([e2] e2))")
    2 (string "(protect (try (error " ev ") ([e f] [(type f) e])))")
    3 (string "(let [r (protect (+ 1 (error " ev ")))] r)")
    4 (string "(try (protect (error " ev ")) ([e] :never))")
    5 (string "(try (do (defer (print \"d\") (error " ev ")) :x) ([e] [:c e]))")
    6 (string "(protect (edefer (print \"ed\") (error " ev ")))")
    7 (string "(try (error " ev ") ([_] :ignored))")
    8 (string "(let [f (fiber/new (fn [] (try (error " ev ") ([e] (yield e) :after))))] [(resume f) (resume f) (fiber/status f)])")
    9 (string "(protect (try (+ :a []) ([e] (error (string \"re: \" e)))))")))

(defn gen-case2 []
  (case (rint 12)
    0 (gen-macro) 1 (gen-loop) 2 (gen-match) 3 (gen-varfn) 4 (gen-strpeg) 5 (gen-marshal)
    6 (gen-sort) 7 (gen-kwsym) 8 (gen-intty) 9 (gen-math) 10 (gen-proto) 11 (gen-errnest)))

# Library functions the other generators never reach (see the coverage note in README.md).
(defn gen-lib []
  (let [a (gen-arr 1) b (gen-arr 1) s (gen-str 1) s2 (gen-str 1) n (gen-num 1)
        i (pick ["0" "1" "2" "3" "-1" "-2" "5" "10"]) bl (pick bit-lits)
        pr (pick ["pos?" "neg?" "zero?" "odd?" "even?" "(fn [x] (> x 1))" "nan?"])
        f1 (pick ["inc" "-" "math/abs" "(fn [x] (* x x))" "string" "type"])
        kw (pick [":a" ":abc" ":" ":Hello"]) sy (pick ["'x" "'abc" "'a/b"])]
    (case (rint 88)
      0 (string "(let [b (buffer " s ")] (" (pick ["buffer/bit-clear" "buffer/bit-toggle" "buffer/bit-set"]) " b " (pick ["0" "3" "9" "17"]) ") b)")
      1 (string "(buffer/bit (buffer " s ") " (pick ["0" "1" "6" "9" "100"]) ")")
      2 (string "(buffer/fill (buffer " s ") " (pick ["0" "65" "255" "-1" "300"]) ")")
      3 (string "(let [b (buffer " s ")] (buffer/push-at b " i " " s2 ") b)")
      4 (string "(buffer/format-at (buffer " s ") " i " \"%d|%s\" " bl " " s2 ")")
      5 (string "(buffer/from-bytes " (string/join (seq [_ :range [0 (rint 4)]] (pick ["65" "0" "255" "256" "97"])) " ") ")")
      6 (string "(let [b (buffer/new " (pick ["0" "4" "100"]) ")] (buffer/push b " s ") [(length b) b])")
      7 (string "(let [b @\"\"] (" (pick ["buffer/push-uint16" "buffer/push-uint32" "buffer/push-uint64"]) " b " (pick [":le" ":be" ":native"]) " " (pick ["0" "1" "258" "65535" "4294967295" "-1"]) ") (string/bytes b))")
      8 (string "(let [b @\"\"] (" (pick ["buffer/push-float32" "buffer/push-float64"]) " b " (pick [":le" ":be"]) " " (pick ["0" "1" "-1.5" "0.1" "1e300" "math/inf"]) ") (string/bytes b))")
      9 (string "(let [b (buffer " s ")] (buffer/trim b) b)")
      10 (string "(" (pick ["array/peek" "array/pop"]) " " a ")")
      11 (string "(let [x " a "] (array/clear x) x)")
      12 (string "(let [x " a "] (array/ensure x " (pick ["0" "5" "20"]) " 2) (array/trim x) x)")
      13 (string "(array/join " a " " b " [" n "])")
      14 (string "(array/new " (pick ["0" "3"]) ")")
      15 (string "(" (pick ["find" "find-index" "count" "take-while" "drop-while" "take-until" "drop-until" "partition-by" "group-by"]) " " pr " " (string "(filter number? " a ")") ")")
      16 (string "(index-of " n " " a ")")
      17 (string "(interpose " n " " a ")")
      18 (string "(mapcat (fn [x] [x x]) " a ")")
      19 (string "(" (pick ["sort-by" "sorted-by"]) " " (pick ["-" "math/abs" "identity"]) " (filter (fn [x] (not (nan? x))) " a "))")
      20 (string "(" (pick ["min-of" "max-of" "mean" "product" "geomean" "first" "last" "empty?" "every?" "any?" "extreme <"]) " " a ")")
      21 (string "(" (pick ["reverse!" "reverse"]) " " a ")")
      22 (if (chance 0.5) (string "(" (pick ["reduce2" "accumulate2"]) " " (pick ["+" "*" "max" "-"]) " " a ")")
            (string "(" (pick ["reduce" "accumulate"]) " " (pick ["+" "*" "max" "-"]) " 0 " a ")"))
      23 (string "(" (pick ["keys" "values" "pairs" "invert" "table/clone" "struct/to-table"]) " " (gen-dict-lit "{") ")")
      24 (string "(zipcoll " a " " b ")")
      25 (string "(from-pairs (map (fn [x] [x (type x)]) " a "))")
      26 (string "(let [t " (gen-dict-lit "@{") "] (merge-into t " (gen-dict-lit "{") ") t)")
      27 (string "(let [t " (gen-dict-lit "@{") "] (table/clear t) t)")
      28 (string "(let [p " (gen-dict-lit "{") " s (struct/with-proto p :a 9)] [(get s " (gen-key) ") (struct/rawget s " (gen-key) ") (struct/getproto s) (struct/proto-flatten s)])")
      29 (string "(let [t (table/setproto " (gen-dict-lit "@{") " " (gen-dict-lit "@{") ")] [(table/proto-flatten t) (getproto t)])")
      30 (string "(table/new " (pick ["0" "10"]) ")")
      31 (string "(put-in @{} [" (gen-key) " " (gen-key) "] " n ")")
      32 (string "(update-in @{:a @{:b 1}} [:a " (pick [":b" ":c"]) "] (fn [x] (if x (+ x 1) :new)))")
      33 (string "[(" (pick ["keyword/slice" "symbol/slice"]) " " (pick [kw sy s]) " " i ") (keyword " s ") (symbol " s ")]")
      34 (string "[(keyword? " kw ") (symbol? " sy ") (string? " s ") (buffer? " s ") (array? " a ") (tuple? " a ") (table? @{}) (struct? {}) (boolean? " n ") (nil? " n ") (function? inc) (cfunction? inc) (fiber? 1)]")
      35 (string "[(true? " n ") (false? false) (truthy? " n ") (one? " n ") (bytes? " s ") (indexed? " a ") (lengthable? " n ") (idempotent? " a ") (has-key? " (gen-dict-lit "{") " " (gen-key) ") (has-value? " a " " n ")]")
      36 (string "(" (pick ["math/acos" "math/asin" "math/atan" "math/cos" "math/tan" "math/sinh" "math/cosh" "math/tanh" "math/acosh" "math/asinh" "math/atanh" "math/erf" "math/erfc" "math/exp2" "math/expm1" "math/log1p" "math/gamma" "math/log-gamma"]) " " (pick num-lits) ")")
      37 (string "(math/frexp " n ")")
      38 (string "(math/ldexp " (pick num-lits) " " (pick ["0" "1" "-3" "10" "1100" "-1100"]) ")")
      39 (string "(math/next " (pick num-lits) " " (pick num-lits) ")")
      40 (string "[math/e math/-inf math/int32-max math/int32-min]")
      41 (string "(let [r (math/rng " (pick ["1" "42" "7"]) ")] [(math/rng-int r " (pick ["1" "10" "1000"]) ") (math/rng-uniform r) (length (math/rng-buffer r 5))])")
      42 (string "(memcmp " s " " s2 ")")
      43 (string "[(compare= " n " " (gen-num 1) ") (compare< " n " " (gen-num 1) ") (compare> " s " " s2 ") (compare<= 1 2 3) (compare>= 3 2 2)]")
      44 (string "[(deep= " a " " b ") (deep-not= " a " " (pick [a b]) ") (deep= " (gen-dict-lit "@{") " " (gen-dict-lit "@{") ")]")
      45 (string "(" (pick ["tuple/brackets" "tuple/join"]) " " (pick ["[1 2]" "(tuple 1 :a)" "[]"]) (if (chance 0.5) " [3] @[4 5]" "") ")")
      46 (string "((" (pick ["comp" "juxt"]) " " f1 " " (pick ["inc" "-" "math/abs"]) ") " n ")")
      47 (string "((complement " pr ") " n ")")
      48 (string "((partial " (pick ["+" "*" "max" "string"]) " " n ") " n " " i ")")
      49 (string "(chr " (pick [`"a"` `"A"` `"\n"`]) ")")
      50 (string "(catseq [x :in " a "] [x x])")
      51 (string "(tabseq [x :in " a " :when (number? x)] x (* 2 x))")
      52 (string "(-?> " (pick ["nil" n]) " inc (- 1))")
      53 (string "(as-> " n " x (+ x 1) (* x 2))")
      54 (string "(if-let [x " (pick ["nil" "false" n]) "] [:yes x] :no)")
      55 (string "(when-let [x " (pick ["nil" n]) " y " (pick ["false" "2"]) "] [x y])")
      56 (string "(forv i 0 " (pick ["3" "5"]) " (if (= i 1) (++ i)) (prin i)) (print)")
      57 (string "(let [x @[]] (loop [i :down [" (pick ["5" "3"]) " 0] :unless (= i 2)] (array/push x i)) x)")
      58 (string "(walk " f1 " " a ")")
      59 (string "(postwalk (fn [x] (if (number? x) (inc x) x)) [1 [2 (3 4)] " a "])")
      60 (string "(prewalk (fn [x] (if (number? x) (inc x) x)) [1 [2 (3 4)] " a "])")
      61 (string "[(" (pick ["peg/find" "peg/find-all"]) " " (pick [":d" "\"a\"" "~(set \"ab \")" ":s+"]) " " s ") (peg/match (peg/compile ~(some :w)) " s ")]")
      62 (string "(" (pick ["peg/replace" "peg/replace-all"]) " " (pick [":d" "\"a\"" "~(set \"ab \")"]) " " (pick [`"Z"` `""` "string/ascii-upper"]) " " s ")")
      63 (string "(if-not " n " :a :b)")
      64 (string "(label out (each x " a " (if (" pr " x) (return out x))) :none)")
      65 (string "(prompt :t (propagate (protect (return :t " n ")) (fiber/current)))")
      66 (string "(flatten-into @[0] [" a " [" n "]])")
      67 (string "(table " (string/join (seq [_ :range [0 (rint 3)]] (string (gen-key) " " (gen-num 0))) " ") ")")
      68 (string "(let [d " (gen-dict-lit "{") " o @[]] (eachk k d (array/push o k)) (eachp [k v] d (array/push o v)) (sort o (fn [x y] (< (string/format \"%q\" x) (string/format \"%q\" y)))))")
      69 (string "(apply " (pick ["+" "max" "string" "array"]) " " n " " a ")")
      70 (string "(do (var x " n ") (" (pick ["%=" "+=" "*=" "/=" "-="]) " x " (pick ["2" "3" "-1" "0.5"]) ") x)")
      71 (string "(do (var x " (pick ["true" "false" "nil"]) ") (toggle x) x)")
      72 (string "(do (var zz " (pick ["nil" "false" n]) ") (default zz 7) zz)")
      73 (if (chance 0.5) (string "(-?>> " (pick ["nil" a]) " (map inc) (filter odd?))")
            (string "(as?-> " (pick ["nil" n]) " x (+ x 1) (if (> x 2) x) (* 2 x))"))
      74 (string "(" (pick ["all" "some"]) " " pr " " (string "(filter number? " a ")") ")")
      75 (string "((juxt* inc dec (fn [x] (* 2 x))) " n ")")
      76 (string "(do (printf \"%q|\" " a ") (prinf \"%d.\" " bl ") (xprint stdout " s ") (xprintf stdout \"%s!\" " s ") (xprinf stdout \"<%d>\" " bl ") (print) :done)")
      77 (string "(with-syms [q] (type q))")
      78 (string "(parse-all " (pick [`"1 2 (3)"` `"[a] :b"` `""` `"@{:a 1} \"s\""`]) ")")
      79 (string "[(abstract? " (pick ["stdout" "1" "(peg/compile 1)"]) ") (fiber/can-resume? (coro 1)) (fiber/maxstack (fiber/new (fn [] 1)))]")
      80 (string "(thaw " (pick ["{:a [1 2]}" "[{:b 1} \"s\"]" "'(1 2)" (string "(freeze " a ")")]) ")")
      81 (string "(do (def t (table/weak 4)) (put t :a 1) [(length t) (get t :a)])")
      82 (string "(let [f (fiber/new (fn [] (setdyn :q " n ") (dyn :q)))] (fiber/setenv f @{}) [(resume f) (dyn :q)])")
      83 (string "(with-dyns [:qq " n "] (dyn :qq))")
      84 (string "(let [x @{:a 1}] (with [y x (fn [z] (put z :closed true))] (put y :b 2)) x)")
      85 (string "(do (def t " (gen-dict-lit "{") ") (var k (next t)) (var c 0) (while (not= k nil) (++ c) (set k (next t k))) c)")
      86 (string "(when-with [x " (pick ["nil" "@{:a 1}"]) " (fn [z] (put z :c 1))] (put x :d 2) x)")
      87 (string "(delay (+ 1 " n "))") )))

(defn gen-case []
  (case (rint 16)
    0 (gen-num 4) 1 (gen-num 3) 2 (gen-str 3) 3 (gen-arr 3) 4 (gen-coll)
    5 (gen-destructure) 6 (gen-closure) 7 (gen-fiber) 8 (gen-peg) 9 (gen-misc)
    10 (gen-buf) 11 (gen-err) 12 (gen-lib) 13 (gen-lib) 14 (gen-lib) 15 (gen-lib)))

(print "(defn show [x]")
(print "  (cond (dictionary? x) (string/format \"%s %q\" (type x) (sort (pairs x)))")
(print "        (string/format \"%q\" x)))")
(for i 0 ncases
  (def body (case tset "1" (gen-case) "2" (gen-case2) (if (chance 0.5) (gen-case) (gen-case2))))
  # hash output is implementation-specific; drop it but keep the case for crash coverage.
  (def body (string/replace-all "(hash 1)" "(do (hash 1) :h)" body))
  (printf "(print \"## %d\")" i)
  (def body (if (string/has-prefix? "TOP" body)
              (let [[top expr] (string/split "@@" (string/replace-all "@N@" (string i) (string/slice body 3)))]
                (print top) expr)
              body))
  (printf "(try (print (show (do %s))) ([e] (print \"error: \" (describe e))))" body))
