# disasm of native functions whose source uses the boot.janet macros janetc lowers itself
# (try, loop, seq, catseq, tabseq, generate, coro, short-fn, match): the bytecode compiler
# expands ports of those macros, and asm of the result behaves as the native function.
(defn rt [f & args] (apply (asm (disasm f)) args))
(defn check [name f & args]
  (def a (apply f args))
  (def b (apply rt f args))
  (printf "%s %q %s" name a (if (deep= a b) "same" (string/format "DIFF %q" b))))

(defn uses-try [x] (try (error x) ([e] [:caught e])))
(defn uses-try2 [x] (try (+ x 1) ([e f] [:caught (fiber? f)])))
(check "try" uses-try "boom")
(check "try-ok" uses-try2 1)
(check "try-fiber" uses-try2 "s")

(defn sf [xs] (map |(+ $ 1) xs))
(defn sf2 [xs] (map |[$0 $1 (length $&)] xs xs))
(defn sf3 [] (|(string $1 $0) "a" "b"))
(check "short-fn" sf [1 2 3])
(check "short-fn-args" sf2 [1 2])
(check "short-fn-index" sf3)

(defn lp [n] (def acc @[]) (loop [i :range [0 n] :when (odd? i) j :down [i 0]] (array/push acc [i j])) acc)
(defn lp2 [xs] (var s 0) (loop [x :in xs :while (< x 10) :let [y (* 2 x)]] (+= s y)) s)
(defn lp3 [t] (sort (seq [[k v] :pairs t :after nil] (string k v))))
(defn lp4 [n] (seq [i :range-to [1 n] :repeat 2] i))
(defn lp5 [n] (seq [i :down-to [n 0 2] :unless (= i 4) :before nil] i))
(defn lp6 [] (var i 0) (seq [x :iterate (if (< i 3) (++ i)) :until (> x 5)] x))
(defn lp7 [t] (sort (seq [k :keys t] k)))
(check "loop" lp 6)
(check "loop-while-let" lp2 [1 2 3 20 4])
(check "seq-pairs" lp3 {:a 1 :b 2})
(check "seq-repeat" lp4 3)
(check "seq-down-to" lp5 8)
(check "seq-iterate" lp6)
(check "seq-keys" lp7 {:x 1 :y 2})

(defn gen [n] (seq [x :in (generate [i :range [0 n]] (* i i))] x))
(defn co [] (def f (coro (yield 1) (yield 2) 3)) (def a (resume f)) (def b (resume f)) (def c (resume f)) [a b c])
(defn ts [xs] (tabseq [x :in xs] x (* x x)))
(defn cs [xs] (catseq [x :in xs] [x x]))
(check "generate" gen 5)
(check "coro" co)
(check "tabseq" ts [1 2])
(check "catseq" cs [1 2])

(defn mt [x]
  (match x
    [:add a b] (+ a b)
    [:neg a] (- a)
    {:k v} [:dict v]
    (n (number? n) (> n 2)) [:num n]
    [a & r] [:rest a r]
    'sym :quoted
    _ :other))
(defn mt2 [x y] (match [x y] [a a] :same [(@ y) _] :y-first [a b] (+ a b)))
(defn mt3 [x] (match x [a b $] [:exact a b] 7 :seven))
(each v [[:add 1 2] [:neg 3] {:k 9} 5 1 [1 2 3] 'sym "str"] (check "match" mt v))
(check "match-unify" mt2 1 1)
(check "match-unify" mt2 3 4)
(check "match-exact" mt3 [1 2])
(check "match-exact" mt3 [1 2 3])
(check "match-literal" mt3 7)

# The expansions really are compiled: these show bytecode, not the arity-only view.
(each f [uses-try sf lp lp3 gen co mt]
  (print (not (nil? (disasm f :bytecode)))))

# Nested closures disassemble as the funcdef Janet's compiler gives them inside their
# top-level function.
(def adder (fn [x] (fn [y] (+ x y))))
(def inner (adder 1))
(pp (disasm inner :bytecode))
(pp (disasm inner :environments))
(pp (disasm inner :symbolmap))
(print (deep= (disasm inner :bytecode) (in (in (disasm adder :defs) 0) :bytecode)))
(defn mk [n] (seq [i :range [0 n]] (fn [] (* i 10))))
(pp (map |(disasm $ :bytecode) (mk 2)))
