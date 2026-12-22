# Differential fuzzing of stack traces: writes N small Janet programs, each ending in an
# uncaught error (or printing traces and debug/stack frames of one), to DIR/t-SEED-I.janet.
# A program may import DIR/m-SEED-I.janet, written next to it.
# Usage: gen-trace SEED N DIR   (see fuzz/run.sh, FUZZ_TRACE)
# Programs are deterministic and print no addresses; where a form's calls start on their own
# lines and columns is random, since positions are what is compared.

(def args (dyn :args))
(def seed (scan-number (or (get args 1) "1")))
(def nprogs (scan-number (or (get args 2) "10")))
(def dir (or (get args 3) "."))

(var rng nil)
(defn rint [n] (math/rng-int rng n))
(defn chance [p] (< (math/rng-uniform rng) p))
(defn pick [xs] (in xs (rint (length xs))))

# ---- program state ----
(var counter 0)
(var fails nil)      # functions of the program that raise: [name kind]
(var helpers nil)    # functions that return a number, one argument
(var macros? nil)    # the program's macros were written
(defn fresh [p] (string p (++ counter)))

# ---- forms: tuples are lists, [:sq ...] brackets, [:raw s] and strings are text ----
(defn put-form [buf x ind]
  (defn items [xs ind]
    (def broken (chance 0.3))
    (eachp [i y] xs
      (when (> i 0)
        (if (if broken (chance 0.7) (chance 0.06))
          (buffer/push buf "\n" (string/repeat " " (+ ind (rint 3))))
          (buffer/push buf (if (chance 0.05) "  " " "))))
      (put-form buf y (+ ind 1 (rint 2)))))
  (cond
    (string? x) (buffer/push buf x)
    (number? x) (buffer/push buf (string x))
    (= (first x) :sq) (do (buffer/push buf "[") (items (tuple/slice x 1) ind) (buffer/push buf "]"))
    (= (first x) :sf) (do (buffer/push buf "|") (put-form buf (in x 1) ind))
    (= (first x) :splice) (do (buffer/push buf ";") (put-form buf (in x 1) ind))
    (do (buffer/push buf "(") (items x ind) (buffer/push buf ")"))))
(defn sq [& xs] [:sq ;xs])

(defn msg [] (string/format "%q" (string "e" (++ counter))))
(defn num [vars] (if (and (not (empty? vars)) (chance 0.6)) (pick vars) (string (rint 9))))

# An expression that returns a number.
(defn val [vars]
  (case (rint 9)
    0 ["+" (num vars) (num vars)]
    1 [(pick helpers) (num vars)]
    2 ["length" (sq (num vars) (num vars))]
    3 ["if" ["<" (num vars) "5"] (num vars) "1"]
    4 [(pick helpers) [(pick helpers) (num vars)]]
    5 ["sum" ["map" (pick helpers) (sq (num vars) "2")]]
    (num vars)))
(defn stmt [vars]
  (case (rint 6)
    0 ["string" (val vars)]
    1 ["when" [">" (num vars) "3"] (val vars)]
    2 ["protect" ["error" (msg)]]
    3 ["each" "q" (sq "1" "2") [(pick helpers) "q"]]
    (val vars)))

# Janet drops an instruction whose result is never used, with its error (bytecode.c,
# janet_bytecode_movopt), so where a value is dropped only calls raise.
(var dropped? false)
(defn in-dropped [x f] (def old dropped?) (set dropped? x) (def r (f)) (set dropped? old) r)

# ---- an expression that raises, directly ----
(defn leaf [vars]
  (def n (num vars))
  (case (if dropped? (pick [2 5 6 8 9 10 11 12 14 15 16 19 20 21 25 26 27]) (rint 30))
    0 ["+" n "nil"]
    1 ["in" (sq "1" n) "10"]
    2 ["string/slice" "nil"]
    3 ["length" n]
    4 [":nomethod" (sq n)]
    5 ["assert" "false" (msg)]
    6 ["errorf" "\"code %d\"" n]
    7 ["put" "nil" ":a" n]
    8 ["math/sqrt" ":a"]
    9 ["map" "inc" "5"]
    10 ["string/repeat" "\"a\"" "-1"]
    11 [["fn" (sq "a") ["+" "a" "nil"]] n]
    12 ["array/push" n "1"]
    13 ["do" ["def" "nf" "nil"] ["nf" n]]
    14 ["apply" ["fn" (sq "a") ["string" "a" ["-" "a" "nil"]]] (sq n)]
    15 ["error" ":kw"]
    16 ["error" n]
    17 ["-" "nil"]
    18 ["<" n "nil" "3"]
    19 ["scan-number" n]
    20 ["assert" "nil"]
    21 ["string/format" "\"%d\"" "\"x\""]
    22 ["*" [(pick helpers) n] "nil" "2"]
    23 ["in" n "1"]
    24 ["do" ["var" "vv" "nil"] ["+=" "vv" n] "vv"]
    ["error" (if (chance 0.3) ["string" (msg) n] (msg))]))

(var raise nil)

(defn named-args [kind vars]
  (case kind
    :var (map (fn [_] (num vars)) (range (rint 4)))
    :opt (if (chance 0.5) [(num vars)] [(num vars) (num vars)])
    :named [":k" (num vars)]
    :keys [":k" (num vars) ":z" "3"]
    :zero []
    :destr [(sq (num vars) (num vars))]
    :rec ["2"]
    [(num vars)]))
(defn quoted [form] ["quote" form])
(defn scan-source [form] (def b @"") (put-form b form 0) (string b))
(defn source [form] (string/format "%q" (scan-source form)))
(var sets? false)    # a top-level set gives a function
(var evals? false)   # the program may evaluate code
# Code that raises, evaluated at run time, which sees the program's globals only.
(defn eval-fail [d]
  (def f (fn [] (in-dropped false (fn [] (raise d [])))))
  (case (rint 7)
    0 ["eval-string" (source (f))]
    1 ["eval-string" (string/format "%q" (string "(def ev 1)\n(defn ef [a]\n  " (scan-source (f)) ")\n(ef ev)"))]
    2 [["compile" (quoted (f)) ["curenv"] (pick [`"some.janet"` ":kw" ":eval"])]]
    3 ["do" ["def" "cf" ["compile" (quoted (f)) ["curenv"] `"c.janet"`]] ["string" ["cf"]]]
    4 ["eval" ["tuple" "error" (msg)]]
    ["eval" (quoted (f))]))
(defn call-fail [vars]
  (def [name kind] (pick fails))
  (def as (named-args kind vars))
  (case (rint 7)
    0 ["apply" name (sq ;as)]
    1 [name [:splice (sq ;as)]]
    2 ["do" ["def" "g" name] ["g" ;as]]
    [name ;as]))

(defn body [d vars]
  # A function body or do block: harmless statements around a form that raises.
  (def out @[])
  (var vs vars)
  (repeat (rint 3)
    (if (chance 0.5)
      (let [v (fresh "v")] (array/push out ["def" v (val vs)]) (set vs [;vs v]))
      (array/push out (stmt vs))))
  (def last? (chance 0.65))
  (array/push out (if last? (raise d vs) (in-dropped true (fn [] (raise d vs)))))
  (unless last? (array/push out (stmt vs)))
  out)
(defn loop-body [d vars] (in-dropped true (fn [] (body d vars))))
(defn fn-body [d vars] (in-dropped false (fn [] (body d vars))))

(defn lam [d params vars]
  (if (chance 0.3)
    ["fn" (fresh "lam") (sq ;params) ;(fn-body d [;vars ;params])]
    ["fn" (sq ;params) ;(fn-body d [;vars ;params])]))
# A function value of one argument that raises when called.
(defn fval [d vars]
  (def one (filter (fn [[_ k]] (index-of k [:one :opt :var :rec])) fails))
  (cond
    (and (not (empty? one)) (chance 0.3)) (in (pick one) 0)
    (chance 0.12) [:sf ["do" "$" (raise (min d 1) vars)]]
    (lam d [(fresh "x")] vars)))

(set raise (fn raise [d vars]
  (def e (- d 1))
  (def x (fresh "x"))
  (if (and evals? (chance 0.2)) (break (eval-fail (max e 0))))
  (if (<= d 0) (if (and (not (empty? fails)) (chance 0.4)) (call-fail vars) (leaf vars))
    (case (rint 100)
      0 ["do" ;(body e vars)]
      1 ["let" (sq x (val vars)) ;(body e [;vars x])]
      2 ["if" ["<" (num vars) "100"] (raise e vars) (val vars)]
      3 ["when" ["<" (num vars) "100"] ;(body e vars)]
      4 ["cond" [">" (num vars) "100"] (val vars) (raise e vars)]
      5 ["case" (num vars) "77" (val vars) (raise e vars)]
      6 ["+" (val vars) (raise e vars)]
      7 ["string" "\"s\"" (raise e vars) (val vars)]
      8 (sq (val vars) (raise e vars))
      9 [(pick helpers) (raise e vars)]
      10 [(lam e [x] vars) (num vars)]
      11 ["apply" (lam e [x] vars) (sq (num vars))]
      12 ["map" (fval e vars) (sq "1" "2")]
      13 ["filter" (fval e vars) (sq "1" "2")]
      14 ["sort-by" (fval e vars) ["array" "3" "1" "2"]]
      15 ["sort" ["array" "3" "1" "2"] ["fn" (sq x "yy") ;(fn-body e [;vars x])]]
      16 ["each" x (sq "1" "2") ;(loop-body e [;vars x])]
      17 ["loop" (sq x (pick [":range" ":in"]) (sq "0" "3")) ;(loop-body e [;vars x])]
      18 ["for" x "0" "3" ;(loop-body e [;vars x])]
      19 ["seq" (sq x ":in" (sq "1" "2")) ;(body e [;vars x])]
      20 ["reduce" ["fn" (sq "acc" x) ;(fn-body e [;vars x])] "0" (sq "1" "2")]
      21 ["while" "true" ;(loop-body e vars) ["break"]]
      22 ["try" (raise e vars) [(sq "err") ["error" "err"]]]
      23 ["try" (raise e vars) [(sq "err" "fib") ["propagate" "err" "fib"]]]
      24 ["try" ["error" (msg)] [(sq "err") ;(body e vars)]]
      25 ["let" (sq (sq "ok" "res") ["protect" (raise e vars)]) ["error" "res"]]
      26 ["defer" (stmt vars) ;(body e vars)]
      27 ["edefer" (stmt vars) ;(body e vars)]
      28 ["with" (sq x (val vars) ["fn" (sq "_") "nil"]) ;(fn-body e [;vars x])]
      29 ["with-dyns" (sq ":fz" "1") ;(body e vars)]
      30 ["resume" ["fiber/new" ["fn" (sq) ;(fn-body e vars)]]]
      31 ["resume" ["coro" ;(fn-body e vars)]]
      32 ["let" (sq "co" ["coro" ["yield" "1"] ;(fn-body e vars)]) ["resume" "co"] ["resume" "co"]]
      33 ["let" (sq "fb" ["fiber/new" ["fn" (sq) ;(fn-body e vars)] ":e"] "rv" ["resume" "fb"])
          (if (chance 0.5) ["if" ["=" ":error" ["fiber/status" "fb"]] ["propagate" "rv" "fb"]] ["error" "rv"])]
      34 ["->" (num vars) (pick helpers) [(fval e vars)]]
      35 ["do" ["defn" x (sq "p") ;(fn-body e [;vars "p"])] [x (num vars)]]
      36 ["do" ["defn" x (sq "p") ;(fn-body e [;vars "p"])] [x (num vars)] (val vars)]
      37 [":go" ["struct" ":go" ["fn" (sq "self" x) ;(fn-body e [;vars x])]] (num vars)]
      38 ["update" ["table" ":a" "1"] ":a" (fval e vars)]
      39 [["partial" ["fn" (sq "a" x) ;(fn-body e [;vars x])] "1"] (num vars)]
      40 [["comp" (fval e vars) (pick helpers)] (num vars)]
      41 ["if-let" (sq x (val vars)) (raise e [;vars x]) "0"]
      42 ["match" (sq "1" (num vars)) (sq "1" x) (raise e [;vars x]) "_" "0"]
      43 ["find" (fval e vars) (sq "1" "2")]
      44 ["and" (val vars) (raise e vars)]
      45 ["or" "nil" (raise e vars)]
      46 ["do" ["var" x (val vars)] ["set" x (raise e vars)] x]
      47 ["prompt" ":tag" ;(body e vars)]
      48 ["label" "lb" ;(body e vars)]
      49 (if macros? ["wrap" (raise e vars)] ["do" (raise e vars)])
      50 (if macros? ["twice" (in-dropped true (fn [] (raise e vars)))] ["do" (raise e vars)])
      # Janet drops a destructuring or an operator no one reads (see dropped?), so not of a number,
      # nor with a &named parameter left nil; and a tail call with too many arguments has no
      # caller frame here (README.md).
      51 (let [fs (filter (fn [[_ k]] (not (index-of k [:destr :zero :named]))) fails)]
           (if (and macros? (not (empty? fs))) ["call-it" (in (pick fs) 0)] (leaf vars)))
      52 ["unless" "false" ;(body e vars)]
      53 ["resume" ["generate" (sq x ":in" (sq "1")) (in-dropped false (fn [] (raise e vars)))]]
      54 ["eachp" (sq "k" x) (sq "5" "6") ;(loop-body e [;vars x])]
      55 ["def" x (in-dropped true (fn [] (raise e vars)))]
      56 ["loop" (sq x ":range" (sq "0" "2") "y" ":range" (sq "0" "2")) ;(loop-body e [;vars x "y"])]
      57 ["when-let" (sq x (val vars)) ;(body e [;vars x])]
      58 ["some" (fval e vars) (sq "1" "2")]
      60 ["repeat" "2" ;(loop-body e vars)]
      61 ["forv" x "0" "2" ;(loop-body e [;vars x])]
      62 ["forever" ;(loop-body e vars) ["break"]]
      63 ["eachk" x (sq "5" "6") ;(loop-body e [;vars x])]
      64 ["loop" (sq x ":in" (sq "1" "2") ":when" ["<" x "5"] ":let" (sq "lt" ["+" x "1"])) ;(loop-body e [;vars x "lt"])]
      65 ["loop" (sq x ":iterate" (num vars) ":while" "true") ;(loop-body e [;vars x]) ["break"]]
      66 ["loop" (sq x ":down" (sq "3" "0") ":repeat" "2") ;(loop-body e [;vars x])]
      67 ["tabseq" (sq x ":in" (sq "1" "2")) x (raise e [;vars x])]
      68 ["catseq" (sq x ":in" (sq "1" "2")) (sq x (raise e [;vars x]))]
      69 ["sorted-by" (fval e vars) (sq "3" "1" "2")]
      70 ["sorted" (sq "3" "1" "2") ["fn" (sq x "yy") ;(fn-body e [;vars x])]]
      71 ["count" (fval e vars) (sq "1" "2")]
      72 ["keep" (fval e vars) (sq "1" "2")]
      73 ["all" (fval e vars) (sq "1" "2")]
      74 [["juxt" (pick helpers) (fval e vars)] (num vars)]
      75 [["complement" (fval e vars)] (num vars)]
      76 ["mapcat" (fval e vars) (sq "1" "2")]
      77 ["group-by" (fval e vars) (sq "1" "2")]
      78 ["find-index" (fval e vars) (sq "1" "2")]
      79 ["postwalk" ["fn" (sq x) ;(fn-body e vars)] (sq "1" "2")]
      80 ["prewalk" ["fn" (sq x) ;(fn-body e vars)] (sq "1" "2")]
      81 ["walk" ["fn" (sq x) ;(fn-body e vars)] (sq "1" "2")]
      82 ["->>" (num vars) (pick helpers) [(fval e vars)]]
      83 ["as->" (num vars) x [(pick helpers) x] (raise e [;vars x])]
      84 ["-?>" (num vars) (pick helpers) [(fval e vars)]]
      85 ["when-with" (sq x (val vars) ["fn" (sq "_") "nil"]) ;(body e [;vars x])]
      86 ["if-with" (sq x (val vars) ["fn" (sq "_") "nil"]) (raise e [;vars x])]
      87 ["do" ["var" x "1"] ["with-vars" (sq x "2") ;(body e [;vars x])]]
      88 ["resume" ["fiber-fn" ":yi" ;(fn-body e vars)]]
      89 ["each" x ["coro" ["yield" "1"] ;(fn-body e vars)] x]
      90 ["let" (sq (sq "p" "q") (sq (num vars) (in-dropped true (fn [] (raise e vars))))) "p"]
      91 ["put" ["table"] ":a" (raise e vars)]
      92 ["if-not" ["<" (num vars) "-5"] (raise e vars) "0"]
      93 ["do" ["defn" x (sq "p" "&opt" "q") ;(fn-body e [;vars "p"])] [x (num vars)]]
      94 [["fn" x (sq "p" "&" "r") ;(fn-body e [;vars "p"])] (num vars) "2" "3"]
      95 ["get" (sq (raise e vars)) "0"]
      96 ["put" ["table"] (raise e vars) "1"]
      97 ["not" (raise e vars)]
      98 ["let" (sq "sf" ["fiber/new" ["fn" (sq) ["yield" "1"] ;(fn-body e vars)]]) ["resume" "sf"]
          ["debug/stacktrace" "sf" `"why"` `"st "`] ["resume" "sf"]]
      99 ["quasiquote" [["unquote" (raise e vars)]]]
      59 ["reduce2" ["fn" (sq "acc" x) ;(fn-body e [;vars x])] (sq "1" "2")]
      (if (and (not (empty? fails)) (chance 0.75)) (call-fail vars) (raise e vars))))))

# Where debug/stack or debug/stacktrace is asked for, instead of or before the error.
(defn show-stack [] ["show-frames" ["debug/stack" ["fiber/current"]]])

(var stacks? false)
(defn defn-fail [d]
  (def name (fresh "f"))
  (def kind (pick [:one :one :one :zero :var :opt :named :keys :destr :rec :mut]))
  (def b (fn [vars] (if stacks? [(show-stack) ;(fn-body d vars)] (fn-body d vars))))
  (def forms
    (case kind
      :one [["defn" name (sq "a") ;(b ["a"])]]
      :zero [["defn" name (sq) ;(b [])]]
      :var [["defn" name (sq "&" "xs") ;(b [])]]
      :opt [["defn" name (sq "a" "&opt" "o") ["default" "o" "4"] ;(b ["a" "o"])]]
      :named [["defn" name (sq "&named" "k") ;(b ["k"])]]
      :keys [["defn" name (sq "&keys" "ks") ;(b [])]]
      :destr [["defn" name (sq (sq "a" "b")) ;(b ["a" "b"])]]
      :rec [["defn" name (sq "n") ["if" ["=" "n" "0"] ["do" ;(b ["n"])]
                                   (if (chance 0.5) [name ["-" "n" "1"]] ["+" "1" [name ["-" "n" "1"]]])]]]
      :mut (let [other (fresh "f")]
             (set sets? true)
             [["var" other "nil"]
              ["defn" name (sq "n") ["if" ["=" "n" "0"] ["do" ;(b ["n"])]
                                     (if (chance 0.5) [other ["-" "n" "1"]] ["string" [other ["-" "n" "1"]]])]]
              (let [f [(sq "n") (if (chance 0.5) [name "0"] ["do" [name "0"] "n"])]]
                ["set" other (if (chance 0.5) ["fn" other ;f] ["fn" ;f])])])))
  [forms name (if (= kind :mut) :rec kind)])

(defn write-forms [buf forms]
  (each f forms
    (when (chance 0.1) (buffer/push buf "# comment\n"))
    (put-form buf f 1)
    (buffer/push buf (if (chance 0.1) "\n\n" "\n"))))

(defn helper-forms []
  (def out @[])
  (repeat 2
    (def h (fresh "h"))
    (array/push out (case (rint 3)
                      0 ["defn" h (sq "x") ["+" "x" "1"]]
                      1 ["defn" h (sq "x") ["def" "y" ["*" "x" "2"]] "y"]
                      ["defn" h (sq "x") ["if" [">" "x" "4"] ["-" "x" "4"] "x"]]))
    (array/push helpers h))
  out)

# A fiber waiting for a child, whose frame is where it last called something.
(def wait-src ``
(var wf nil)
(defn peek []
  (show-top (debug/stack wf))
  (debug/stacktrace wf "waits" "")
  1)
``)
(defn wait-kid [] ["resume" ["fiber/new" ["fn" (fresh "kid") (sq) ;(if (chance 0.3) [(stmt [])] []) (if (chance 0.3) [(pick helpers) ["peek"]] ["peek"])]]])
(defn wait-val [d vars]
  (if (= d 0) (wait-kid)
    (do
      (def w (wait-val (- d 1) vars))
      (case (rint 13)
        0 ["+" (num vars) w]
        1 ["string" (val vars) w]
        2 [(pick helpers) w]
        3 ["do" (stmt vars) w]
        4 ["do" ["def" "wd" [(pick helpers) "2"]] ["+" "wd" w]]
        5 ["if" ["<" [(pick helpers) (num vars)] "100"] w "0"]
        6 ["try" ["do" (stmt vars) w] [(sq "e") "0"]]
        7 ["try" w [(sq "e" "f") "0"]]
        8 ["do" ["for" "wi" "0" "2" [(pick helpers) "wi"] ["string" w]] "0"]
        9 ["do" ["each" "wq" (sq "1" "2") ["string" w] [(pick helpers) "wq"]] "0"]
        10 ["resume" ["fiber/new" ["fn" (fresh "mid") (sq) [(pick helpers) "1"] w]]]
        11 ["let" (sq "wx" [(pick helpers) (num vars)]) ["put" ["table"] ":a" w] "wx"]
        ["defer" (stmt vars) w]))))
(defn wait-forms []
  (def name (fresh "w"))
  (def w (wait-val (+ 1 (rint 2)) ["a"]))
  [["defn" name (sq "a") ;(if (chance 0.7) [(stmt ["a"])] []) ;(if (chance 0.5) [["string" w] (stmt ["a"])] [w])]
   ["set" "wf" ["fiber/new" ["fn" "waits" (sq) [(pick helpers) "0"] [name (string (rint 9))] "0"]]]
   ["resume" "wf"]])

# A macro that fails as it expands, and forms that use it.
(defn macro-forms [d]
  (def name (fresh "mac"))
  [["defmacro" name (sq "x" "&" "more") ;(fn-body d [])]
   (case (rint 4)
     0 [name "1"]
     1 ["defn" (fresh "u") (sq "a") ["string" "a" [name "a" "2"]]]
     2 ["print" ["let" (sq "v" "1") [name "v"]]]
     ["each" "q" (sq "1") ["map" ["fn" (sq "z") [name "z"]] (sq "1")]])])

(def macro-src ``
(defmacro wrap [x] ~(do ,x))
(defmacro twice [x]
  ~(do (string 1) ,x
     (string 2)))
(defmacro call-it [f]
  (with-syms [g]
    ~(let [,g 2] (apply ,f [,g]))))
``)

(def top-src ``
(defn show-top [frames]
  (each fr frames
    (unless (or (fr :c) (= (fr :source) "boot.janet") (nil? (fr :source)))
      (print "T " (or (fr :name) "?") " " (fr :source-line) ":" (fr :source-column) " " (if (fr :tail) "tail" "-")))))
``)
(def show-src ``
(defn show-frames [frames]
  (each fr frames
    (unless (or (fr :c) (= (fr :source) "boot.janet") (nil? (fr :source)) (= (fr :name) "thunk") (= (fr :name) "show-frames"))
      (print "F " (or (fr :name) "?") " " (fr :source) " " (fr :source-line) ":" (fr :source-column) " "
             (if (fr :tail) "tail" "-")))))
``)

(defn program [i]
  # As bytes when it is too large for an integer seed.
  (def n (+ (* seed 100003) i))
  (set rng (math/rng (if (< n 0x7fffffff) n (string n))))
  (set counter 0)
  (set fails @[])
  (set helpers @["inc"])
  (set macros? false)
  (set stacks? (chance 0.15))
  (set evals? (chance 0.25))
  (set sets? false)
  (def buf @"")
  (def file (string "t-" seed "-" i))
  (def mod? (chance 0.12))
  (when mod?
    (def m (string "m-" seed "-" i))
    (def mb @"")
    # Some modules import another one, which may fail as it loads.
    (when (chance 0.25)
      (def nb @"")
      (write-forms nb (helper-forms))
      (when (chance 0.5)
        (write-forms nb [(if (chance 0.5) (raise 1 []) ["def" "loaded" (raise 1 [])])]))
      (set helpers @["inc"])
      (spit (string dir "/n-" seed "-" i ".janet") nb)
      (buffer/push mb "(import ./n-" (string seed) "-" (string i) " :as nn)\n"))
    (when stacks? (buffer/push mb show-src "\n"))
    (write-forms mb (helper-forms))
    (def names @[])
    (repeat (+ 1 (rint 2))
      (def [forms name kind] (defn-fail (rint 3)))
      (write-forms mb forms)
      (array/push fails [name kind]))
    (write-forms mb [["defn" "callit" (sq "f" "x") ;(if (chance 0.5) [["f" "x"]] [["f" "x"] "1"])]])
    (spit (string dir "/" m ".janet") mb)
    (def how (rint 3))
    (def pre (case how 0 "mm/" 1 "" (string m "/")))
    (buffer/push buf (case how 0 (string "(import ./" m " :as mm)\n") 1 (string "(use ./" m ")\n") (string "(import ./" m ")\n")))
    (set fails (map (fn [[n k]] [(string pre n) k]) fails))
    (set helpers (array "inc" ;(map (fn [h] (string pre h)) (array/slice helpers 1))))
    (array/push fails [(string pre "callit") :hof]))
  (when stacks? (buffer/push buf show-src "\n"))
  (buffer/push buf top-src "\n")
  (when (chance 0.3) (set macros? true) (buffer/push buf macro-src "\n"))
  (write-forms buf (helper-forms))
  (def hof (find (fn [[_ k]] (= k :hof)) fails))
  (set fails (filter (fn [[_ k]] (not= k :hof)) fails))
  (repeat (rint 5)
    (def [forms name kind] (defn-fail (rint 4)))
    (write-forms buf forms)
    (array/push fails [name kind]))
  (when (chance 0.15)
    (buffer/push buf wait-src "\n")
    (set sets? true)
    (write-forms buf (wait-forms)))
  (def d (+ 1 (rint 3)))
  (def top (if (and hof (chance 0.5)) [(in hof 0) (fval d []) "3"] (raise d [])))
  (write-forms buf
    (case (rint 20)
      # A macro sees no top-level set and cannot evaluate code (README.md).
      17 (if (or evals? sets?) [top] (macro-forms (rint 4)))
      18 (if mod? [(eval-fail d)]
           (let [m (string "m-" seed "-" i)]
             (def mb @"")
             (write-forms mb (if (and (not evals?) (not sets?) (chance 0.4)) (macro-forms d) [["def" "loaded" "1"] (raise d [])]))
             (spit (string dir "/" m ".janet") mb)
             [(case (rint 4)
                0 ["dofile" (string/format "%q" (string m ".janet"))]
                1 ["string" ["dofile" (string/format "%q" (string m ".janet"))]]
                2 ["require" (string/format "%q" (string "./" m))]
                ["import" (string "./" m)])]))
      0 [["ev/go" ["fn" (sq) ;(fn-body d [])]] ["ev/sleep" "0"] ["print" "\"end\""]]
      1 [["ev/spawn" top] ["ev/sleep" "0"] top]
      2 [["def" "fib" ["fiber/new" ["fn" (sq) ;(fn-body d [])] ":e"]]
         ["def" "res" ["resume" "fib"]]
         ["debug/stacktrace" "fib" "res" (pick [`""` `"pre "` "nil"])]
         ["propagate" "res" "fib"]]
      3 [["def" "main-result" top]]
      4 [["ev/spawn" top] ["ev/spawn" "1" top] ["ev/sleep" "0"]]
      5 [["def" "ch" ["ev/chan" "1"]] ["ev/go" ["fn" (sq) ["ev/take" "ch"] top]] ["ev/give" "ch" "1"] ["ev/sleep" "0"]]
      6 [["try" top [(sq "err" "fib") ["debug/stacktrace" "fib" "err" `""`]]] ["error" (msg)]]
      7 [["ev/call" ["fn" (sq) ;(fn-body d [])]] ["ev/sleep" "0"]]
      8 [top top]
      9 [["ev/gather" (val []) top]]
      10 [["varfn" "vf" (sq "a") ;(fn-body d ["a"])] ["vf" "1"]]
      11 [["def" "sfib" ["coro" ["yield" "1"] top]] ["resume" "sfib"]
          ["show-top" ["debug/stack" "sfib"]] ["resume" "sfib"]]
      [top]))
  (spit (string dir "/" file ".janet") buf))

(for i 0 nprogs (program i))
