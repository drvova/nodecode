# Prelude: the part of Janet's boot.janet that janetc provides in Janet itself.
#
# The compiler splices in only the definitions a program refers to (directly or through
# other prelude definitions), so an unused helper costs nothing. A program's own top-level
# definition of the same name replaces the prelude one. Semantics follow boot.janet of
# Janet 1.43; dictionaries are walked with `eachk`/`eachp` rather than `next`.

# ---- predicates ----------------------------------------------------------------------
(defn true? [x] (= x true))
(defn false? [x] (= x false))
(defn boolean? [x] (= (type x) :boolean))
(defn bytes? [x] (def t (type x)) (or (= t :string) (= t :symbol) (= t :keyword) (= t :buffer)))
(defn indexed? [x] (def t (type x)) (or (= t :array) (= t :tuple)))
(defn dictionary? [x] (def t (type x)) (or (= t :table) (= t :struct)))
# As janet_checkint: exactly representable as a 32-bit signed integer.
(defn int? [x] (and (number? x) (= x (math/floor x)) (<= math/int32-min x math/int32-max)))
(defn nat? [x] (and (int? x) (>= x 0)))
(defn one? [x] (= x 1))
(defn truthy? [x] (if x true false))
(defn lengthable? [x] (or (bytes? x) (indexed? x) (dictionary? x)))
(defn idempotent? [x]
  (def t (type x))
  (if (or (= t :array) (= t :tuple) (= t :table) (= t :struct) (= t :buffer) (= t :symbol))
    false true))
(defn has-key? [ds key] (not= nil (get ds key)))
(defn has-value? [ds value]
  (var found false)
  (each v ds (when (= v value) (set found true) (break)))
  found)

# ---- functions -----------------------------------------------------------------------
(defn errorf [fmt & args] (error (string/format fmt ;args)))
(defn comp [& functions]
  (case (length functions)
    0 identity
    1 (in functions 0)
    (do
      (def fs (reverse functions))
      (fn [& args]
        (var r (apply (in fs 0) args))
        (for i 1 (length fs) (set r ((in fs i) r)))
        r))))
(defn complement [f] (fn [& args] (not (apply f args))))
(defn partial [f & more]
  (if (zero? (length more)) f (fn [& r] (f ;more ;r))))
(defn juxt* [& funs]
  (fn [& args]
    (def ret @[])
    (each f funs (array/push ret (apply f args)))
    (tuple ;ret)))

# ---- searching -----------------------------------------------------------------------
(defn find-index [pred x &opt dflt]
  (var ret dflt)
  (if (dictionary? x)
    (eachk k x (when (pred (in x k)) (set ret k) (break)))
    (for i 0 (length x) (when (pred (in x i)) (set ret i) (break))))
  ret)
(defn find [pred x &opt dflt]
  (var ret dflt)
  (each item x (when (pred item) (set ret item) (break)))
  ret)
(defn index-of [val x &opt dflt]
  (var ret dflt)
  (if (dictionary? x)
    (eachk k x (when (= (in x k) val) (set ret k) (break)))
    (for i 0 (length x) (when (= (in x i) val) (set ret i) (break))))
  ret)
(defn some [pred ind & inds]
  (var res nil)
  (if (empty? inds)
    (each x ind (def r (pred x)) (when r (set res r) (break)))
    (do
      (def n (min (length ind) ;(map length inds)))
      (for i 0 n (def r (pred (in ind i) ;(map (fn [d] (in d i)) inds))) (when r (set res r) (break)))))
  res)
(defn every? [ind]
  (var res true)
  (each x ind (set res x) (unless x (break)))
  res)
(defn all [pred ind & inds]
  (var res true)
  (if (empty? inds)
    (each x ind (unless (set res (pred x)) (break)))
    (do
      (def n (min (length ind) ;(map length inds)))
      (for i 0 n (unless (set res (pred (in ind i) ;(map (fn [d] (in d i)) inds))) (break)))))
  res)
(defn count [pred x & xs]
  (var res 0)
  (if (empty? xs)
    (each v x (when (pred v) (++ res)))
    (do
      (def n (min (length x) ;(map length xs)))
      (for i 0 n (when (pred (in x i) ;(map (fn [d] (in d i)) xs)) (++ res)))))
  res)

# ---- slicing -------------------------------------------------------------------------
(defn- take-n-slice [f n ind]
  (def len (length ind))
  (def m (+ len n))
  (def start (if (< n 0 m) m 0))
  (def end (if (<= 0 n len) n len))
  (f ind start end))
(defn take [n ind]
  (cond
    (indexed? ind) (take-n-slice tuple/slice n ind)
    (bytes? ind) (take-n-slice string/slice n ind)
    (dictionary? ind) (do
                        (def res @{})
                        (var left n)
                        (loop [[i x] :pairs ind :until (< (-- left) 0)] (put res i x))
                        res)
    (do
      (def res @[])
      (var key nil)
      (repeat n
        (if (= nil (set key (next ind key))) (break))
        (array/push res (in ind key)))
      res)))
(defn- drop-n-slice [f n ind]
  (def len (length ind))
  (cond
    (<= 0 n len) (f ind n)
    (< (- len) n 0) (f ind 0 (+ len n))
    (f ind len)))
(defn- drop-n-dict [f n ind]
  (def res (f ind))
  (var left n)
  (loop [[i x] :pairs ind :until (< (-- left) 0)] (put res i nil))
  res)
(defn drop [n ind]
  (cond
    (indexed? ind) (drop-n-slice tuple/slice n ind)
    (bytes? ind) (drop-n-slice string/slice n ind)
    (struct? ind) (drop-n-dict struct/to-table n ind)
    (table? ind) (drop-n-dict table/clone n ind)
    (do
      (var key nil)
      (repeat n
        (if (= nil (set key (next ind key))) (break)))
      ind)))
(defn take-until [pred ind]
  (cond
    (indexed? ind) (tuple/slice ind 0 (or (find-index pred ind) (length ind)))
    (bytes? ind) (string/slice ind 0 (or (find-index pred ind) (length ind)))
    (dictionary? ind) (do
                        (def res @{})
                        (loop [[i x] :pairs ind :until (pred x)] (put res i x))
                        res)
    (do
      (def res @[])
      (loop [x :in ind :until (pred x)] (array/push res x))
      res)))
(defn take-while [pred ind] (take-until (complement pred) ind))
(defn- drop-until-dict [f pred ind]
  (def res (f ind))
  (loop [[i x] :pairs ind :until (pred x)] (put res i nil))
  res)
(defn drop-until [pred ind]
  (cond
    (indexed? ind) (tuple/slice ind (or (find-index pred ind) (length ind)))
    (bytes? ind) (string/slice ind (or (find-index pred ind) (length ind)))
    (struct? ind) (drop-until-dict struct/to-table pred ind)
    (table? ind) (drop-until-dict table/clone pred ind)
    (do
      (find pred ind)
      ind)))
(defn drop-while [pred ind] (drop-until (complement pred) ind))
(defn- partition-slice [f n x]
  (var i 0)
  (def len (length x))
  (def ret @[])
  (while (< i len)
    (array/push ret (f x i (min len (+ i n))))
    (+= i n))
  ret)
(defn partition [n x]
  (cond
    (indexed? x) (partition-slice tuple/slice n x)
    (bytes? x) (partition-slice string/slice n x)
    (partition-slice tuple/slice n (values x))))

# ---- building collections ------------------------------------------------------------
(defn mapcat [f ind & inds]
  (def res @[])
  (each x (map f ind ;inds) (array/concat res x))
  res)
(defn keep [pred ind & inds]
  (def res @[])
  (each y (map pred ind ;inds) (if y (array/push res y)))
  res)
(defn interpose [sep ind]
  (def res @[])
  (var first? true)
  (each x ind
    (if first? (set first? false) (array/push res sep))
    (array/push res x))
  res)
(defn interleave [& cols] (mapcat tuple ;cols))
(defn distinct [xs]
  (def ret @[])
  (def seen @{})
  (each x xs (unless (in seen x) (put seen x true) (array/push ret x)))
  ret)
(defn flatten-into [into ind]
  (each elt ind (if (indexed? elt) (flatten-into into elt) (array/push into elt)))
  into)
(defn flatten [ind] (flatten-into @[] ind))
(defn frequencies [x]
  (def freqs @{})
  (each v x (put freqs v (inc (in freqs v 0))))
  freqs)
(defn group-by [f x]
  (def ret @{})
  (each v x
    (def y (f v))
    (def arr (get ret y))
    (if arr (array/push arr v) (put ret y @[v])))
  ret)
(defn partition-by [f x]
  (def ret @[])
  (var span nil)
  (var categ nil)
  (var new? true)
  (each v x
    (def y (f v))
    (cond
      new? (do (set new? false) (set categ y) (set span @[v]) (array/push ret span))
      (= categ y) (array/push span v)
      (do (set categ y) (set span @[v]) (array/push ret span))))
  ret)
(defn invert [x]
  (def ret @{})
  (eachk k x (put ret (in x k) k))
  ret)
(defn zipcoll [ks vs]
  (def res @{})
  (def n (min (length ks) (length vs)))
  (for i 0 n (put res (in ks i) (in vs i)))
  res)
(defn from-pairs [ps]
  (def ret @{})
  (each [k v] ps (put ret k v))
  ret)
(defn kvs [dict]
  (def ret @[])
  (eachk k dict (array/push ret k (in dict k)))
  ret)
(defn merge-into [tab & dicts]
  (each d dicts (eachk k d (put tab k (in d k))))
  tab)
(defn merge [& dicts]
  (def container @{})
  (each d dicts (eachk k d (put container k (in d k))))
  container)

# ---- nested access -------------------------------------------------------------------
(defn get-in [ds ks &opt dflt]
  (var d ds)
  (each k ks (set d (get d k)) (if (= nil d) (break)))
  (if (= nil d) dflt d))
(defn- descend [x ks]
  (var d x)
  (for i 0 (- (length ks) 1)
    (def k (get ks i))
    (def v (get d k))
    (if (= nil v)
      (let [newv @{}] (put d k newv) (set d newv))
      (set d v)))
  d)
(defn put-in [x ks val]
  (if (zero? (length ks)) (error "expected at least 1 key in ks"))
  (put (descend x ks) (last ks) val)
  x)
(defn update-in [x ks f & args]
  (if (zero? (length ks)) (error "expected at least 1 key in ks"))
  (def d (descend x ks))
  (def k (last ks))
  (put d k (f (get d k) ;args))
  x)
(defn update [x key f & args]
  (put x key (f (get x key) ;args)))

# ---- ordering and numbers ------------------------------------------------------------
(defn sort-by [f x] (sort x (fn [i j] (< (f i) (f j)))))
(defn sorted-by [f ind] (sorted ind (fn [x y] (< (f x) (f y)))))
(defn extreme [order args]
  (var ret nil)
  (var first? true)
  (each x args
    (if first? (do (set first? false) (set ret x)) (if (order x ret) (set ret x))))
  ret)
(defn max-of [args] (extreme > args))
(defn min-of [args] (extreme < args))
# Polymorphic compare: a :compare method on either argument wins over cmp.
(defn compare [x y]
  (def f (get x :compare))
  (def f-res (if f (f x y)))
  (if f-res
    f-res
    (do
      (def g (get y :compare))
      (def g-res (if g (- (g y x))))
      (if g-res g-res (cmp x y)))))
(defn- compare-reduce [op xs]
  (var res true)
  (var x (get xs 0))
  (for i 1 (length xs)
    (def y (in xs i))
    (if (op (compare x y) 0) (set x y) (do (set res false) (break))))
  res)
(defn compare= [& xs] (compare-reduce = xs))
(defn compare< [& xs] (compare-reduce < xs))
(defn compare<= [& xs] (compare-reduce <= xs))
(defn compare> [& xs] (compare-reduce > xs))
(defn compare>= [& xs] (compare-reduce >= xs))
(defn mean [x]
  (if (lengthable? x)
    (if (zero? (length x)) math/nan (/ (sum x) (length x)))
    (do
      (var accum 0)
      (var total 0)
      (each v x (+= accum v) (++ total))
      (if (zero? total) math/nan (/ accum total)))))
(defn product [xs]
  (var acc 1)
  (each x xs (set acc (* acc x)))
  acc)
(defn geomean [xs]
  (var acc 0)
  (each x xs (+= acc (math/log x)))
  (math/exp (/ acc (length xs))))
(defn deep= [x y]
  (def tx (type x))
  (cond
    (not= tx (type y)) false
    (or (= tx :array) (= tx :tuple))
    (and (= (length x) (length y))
         (do (var same true)
           (for i 0 (length x) (unless (deep= (in x i) (in y i)) (set same false) (break)))
           same))
    (or (= tx :table) (= tx :struct))
    (and (= (length x) (length y))
         (do (var same true)
           (eachk k x (unless (deep= (in x k) (get y k)) (set same false) (break)))
           same))
    (= tx :buffer) (= (string x) (string y))
    (= x y)))
(defn deep-not= [x y] (not (deep= x y)))
(defn freeze [x]
  (case (type x)
    :array (tuple ;(map freeze x))
    :tuple (tuple ;(map freeze x))
    :table (do (def kv @[]) (eachk k x (array/push kv (freeze k) (freeze (in x k)))) (struct ;kv))
    :struct (do (def kv @[]) (eachk k x (array/push kv (freeze k) (freeze (in x k)))) (struct ;kv))
    :buffer (string x)
    x))
(defn thaw [ds]
  (case (type ds)
    :array (map thaw ds)
    :tuple (map thaw ds)
    :table (do (def t @{}) (eachp [k v] (table/proto-flatten ds) (put t (thaw k) (thaw v))) t)
    :struct (do (def t @{}) (eachp [k v] (struct/proto-flatten ds) (put t (thaw k) (thaw v))) t)
    :string (buffer ds)
    ds))

# ---- macros --------------------------------------------------------------------------
(defmacro if-let [bindings tru &opt fal]
  (def len (length bindings))
  (if (= 0 len) (error "expected at least 1 binding"))
  (if (odd? len) (error "expected an even number of bindings"))
  # Janet expands fal once (macexvar) before copying it into each failure branch, so its
  # macros run once (issue #1191). Here a compound fal is instead written once, after the
  # chain, selected by a flag the failure branches clear.
  (def once (and (> len 2) (indexed? fal)))
  (def ok (if once (gensym)))
  (def res (if once (gensym)))
  (def fal1 (if once ~(do (set ,ok false) nil) fal))
  (defn aux [i]
    (if (>= i len)
      tru
      (do
        (def bl (in bindings i))
        (def br (in bindings (+ 1 i)))
        (if (symbol? bl)
          ~(if (def ,bl ,br) ,(aux (+ 2 i)) ,fal1)
          (let [sym (gensym)]
            ~(if (def ,sym ,br)
               (do (def ,bl ,sym) ,(aux (+ 2 i)))
               ,fal1))))))
  (if once
    ~(do (var ,ok true) (def ,res ,(aux 0)) (if ,ok ,res ,fal))
    (aux 0)))
(defmacro when-let [bindings & body] ~(if-let ,bindings (do ,;body)))
(defmacro if-not [condition then &opt else] ~(if ,condition ,else ,then))
(defmacro assert [x &opt err]
  (def v (gensym))
  ~(do (def ,v ,x) (if ,v ,v (error ,(if err err (string/format "assert failure in %j" x))))))
(defmacro default [sym val] ~(def ,sym (if (= nil ,sym) ,val ,sym)))
(defmacro with-syms [syms & body]
  (def bs @[])
  (each s syms (array/push bs s ~(gensym)))
  ~(let [,;bs] ,;body))
(defmacro defer [form & body]
  (def r (gensym))
  (def e (gensym))
  ~(do (def ,r (try (do ,;body) ([,e] ,form (error ,e)))) ,form ,r))
(defmacro edefer [form & body]
  (def e (gensym))
  ~(try (do ,;body) ([,e] ,form (error ,e))))
(defmacro forv [i start stop & body]
  ~(do (var ,i ,start) (while (< ,i ,stop) ,;body (++ ,i))))
(defmacro forever [& body] ~(while true ,;body))
(defmacro juxt [& funs]
  (def parts @[])
  (def args (gensym))
  (each f funs (array/push parts ~(apply ,f ,args)))
  ~(fn [& ,args] [,;parts]))
(defmacro -?> [x & forms]
  (var acc x)
  (each n forms
    (def s (gensym))
    (def [h t] (if (= :tuple (type n)) [(in n 0) (tuple/slice n 1)] [n []]))
    (set acc ~(do (def ,s ,acc) (if (= nil ,s) nil (,h ,s ,;t)))))
  acc)
(defmacro -?>> [x & forms]
  (var acc x)
  (each n forms
    (def s (gensym))
    (def [h t] (if (= :tuple (type n)) [(in n 0) (tuple/slice n 1)] [n []]))
    (set acc ~(do (def ,s ,acc) (if (= nil ,s) nil (,h ,;t ,s)))))
  acc)
(defmacro with-dyns [bindings & body]
  (def olds @[])
  (def sets @[])
  (def restores @[])
  (var i 0)
  (while (< i (length bindings))
    (def o (gensym))
    (def k (in bindings i))
    (array/push olds o ~(dyn ,k))
    (array/push sets ~(setdyn ,k ,(in bindings (+ i 1))))
    (array/push restores ~(setdyn ,k ,o))
    (+= i 2))
  (def r (gensym))
  (def e (gensym))
  ~(let [,;olds]
     ,;sets
     (def ,r (try (do ,;body) ([,e] ,;restores (error ,e))))
     ,;restores
     ,r))
(defmacro with [[binding ctor dtor] & body]
  (def e (gensym))
  (def r (gensym))
  (def close (if dtor dtor :close))
  ~(do (def ,binding ,ctor)
     (def ,r (try (do ,;body) ([,e] (,close ,binding) (error ,e))))
     (,close ,binding)
     ,r))

# ---- control and walking -----------------------------------------------------------
(defmacro prompt [tag & body]
  (with-syms [res target payload fib]
    ~(do
       (def ,fib (fiber/new (fn [] [,tag (do ,;body)]) :i0))
       (def ,res (resume ,fib))
       (def [,target ,payload] ,res)
       (if (= ,tag ,target) ,payload (propagate ,res ,fib)))))
(defmacro label [name & body]
  ~(do (def ,name @"") (prompt ,name ,;body)))
(defn return [to &opt value] (signal 0 [to value]))
(defn postwalk [f form] (f (walk (fn [x] (postwalk f x)) form)))
(defn prewalk [f form] (walk (fn [x] (prewalk f x)) (f form)))
(defmacro as-> [x as & forms]
  (var prev x)
  (each form forms
    (def sym (gensym))
    (def nxt (prewalk (fn [y] (if (= y as) sym y)) form))
    (set prev ~(let [,sym ,prev] ,nxt)))
  prev)
(defmacro as?-> [x as & forms]
  (var prev x)
  (each form forms
    (def sym (gensym))
    (def nxt (prewalk (fn [y] (if (= y as) sym y)) form))
    (set prev ~(if-let [,sym ,prev] ,nxt)))
  prev)
(defmacro tabseq [head key-body & value-body]
  (def accum (gensym))
  ~(do (def ,accum @{}) (loop ,head (put ,accum ,key-body (do ,;value-body))) ,accum))
(defmacro catseq [head & body]
  (def accum (gensym))
  ~(do (def ,accum @[]) (loop ,head (array/concat ,accum (do ,;body))) ,accum))
(defn reduce2 [f ind]
  (var res nil)
  (var first? true)
  (each x ind (if first? (do (set first? false) (set res x)) (set res (f res x))))
  res)
(defn accumulate [f init ind]
  (var res init)
  (def ret @[])
  (each x ind (array/push ret (set res (f res x))))
  ret)
(defn accumulate2 [f ind]
  (var res nil)
  (var first? true)
  (def ret @[])
  (each x ind
    (if first? (do (set first? false) (set res x)) (set res (f res x)))
    (array/push ret res))
  ret)
(defn file/lines [file]
  (fiber/new (fn [] (while true (def line (file/read file :line)) (if line (yield line) (break))))))
(defn eprinf [fmt & args] (eprin (string/format fmt ;args)))
(defn prinf [fmt & args] (prin (string/format fmt ;args)))
# Janet adds the form's line and column; janetc keeps no source positions, so the
# "trace:" form without them is used (as Janet does for a form without a sourcemap).
(defmacro tracev [x]
  (def s (gensym))
  ~(upscope (def ,s ,x)
     (eprinf "trace: %j is " ',x)
     (eprintf "%q" ,s)
     ,s))
# janetc has no VM frames and no runtime compiler. These minimal stand-ins let code that
# mentions them (such as Janet's test/helper.janet) compile: debug/stack returns one
# placeholder frame with no source position, and debug/stacktrace prints only the error line.
# compile, eval and friends belong to janetc's opt-in eval mode (lib/janetc/lower.sls).
(defn debug/stack [fiber] @[@{:name "<unknown>" :source "<unknown>" :source-line 0 :source-column 0}])
(defn debug/stacktrace [fiber &opt err prefix]
  (eprint (or prefix "") "error: " (if (bytes? err) err (describe err)))
  fiber)

# ---- more boot.janet macros and functions -------------------------------------------
# janet/version is the Janet release whose semantics janetc follows (src/conf/janetconf.h);
# janet/build names the implementation in place of a git commit.
(def janet/version "1.43.1")
(def janet/build "janetc")
# Dynamic binding names, as defdyn makes them.
(def *lint-warn* :lint-warn)
(def *out* :out)
(def *err* :err)
(def *err-color* :err-color)
(def *executable* :executable)
(def *current-file* :current-file)
(def *debug* :debug)
(def *macro-lints* :macro-lints)
(def *macro-form* :macro-form)
(def *redef* :redef)
(def *exit* :exit)
(def *exit-value* :exit-value)
(def *task-id* :task-id)
(def *optimize* :optimize)
(def *lint-error* :lint-error)
(def *lint-levels* :lint-levels)
(def *defdyn-prefix* :defdyn-prefix)
(def *syspath* :syspath)
# Lints are collected by compile's lints argument (eval mode); elsewhere this does nothing.
(defn maclintf [level fmt & args]
  (def lints (dyn *macro-lints*))
  (if lints
    (do
      (def form (dyn *macro-form*))
      (def [l c] (if (tuple? form) (tuple/sourcemap form) [nil nil]))
      (def l (if (not= -1 l) l))
      (def c (if (not= -1 c) c))
      (def msg (string/format fmt ;args))
      (array/push lints [level l c msg])))
  nil)
(defmacro protect [& body]
  (def f (gensym))
  (def r (gensym))
  ~(let [,f (fiber/new (fn [] ,;body) :ie)
         ,r (resume ,f)]
     [(not= :error (fiber/status ,f)) ,r]))
(defmacro chr [c]
  (unless (and (string? c) (= (length c) 1))
    (error (string/format "expected string of length 1, got %v" c)))
  (in c 0))
(defmacro assertf [x fmt & args]
  (def v (gensym))
  ~(do (def ,v ,x) (if ,v ,v (errorf ,fmt ,;args))))
(defmacro with-vars [vars & body]
  (def len (length vars))
  (unless (even? len) (error "expected even number of argument to vars"))
  (def saveold @[])
  (def setnew @[])
  (def restoreold @[])
  (var i 0)
  (while (< i len)
    (def t (gensym))
    (array/push saveold ~(def ,t ,(in vars i)))
    (array/push setnew ~(set ,(in vars i) ,(in vars (+ i 1))))
    (array/push restoreold ~(set ,(in vars i) ,t))
    (+= i 2))
  (def ret (gensym))
  (def f (gensym))
  ~(do
     ,;saveold
     (def ,f (fiber/new (fn [] ,;setnew ,;body) :ti))
     (def ,ret (resume ,f))
     ,;restoreold
     (if (= (fiber/status ,f) :dead) ,ret (propagate ,ret ,f))))
(defmacro when-with [[binding ctor dtor] & body]
  ~(when-let [,binding ,ctor] (with [,binding ,binding ,dtor] ,;body)))
(defmacro if-with [[binding ctor dtor] truthy &opt falsey]
  ~(if-let [,binding ,ctor] (with [,binding ,binding ,dtor] ,truthy) ,falsey))
# Janet passes the table as fiber/new's environment argument; janetc's fiber/new takes no
# third argument, so the environment is attached with fiber/setenv before the first resume.
(defmacro with-env [env & body]
  ~(resume (fiber/setenv (fiber/new (fn [] ,;body) "") ,env)))
(defmacro delay [& forms]
  (def state (gensym))
  (def loaded (gensym))
  ~((fn []
      (var ,state nil)
      (var ,loaded nil)
      (fn []
        (if ,loaded
          ,state
          (do (set ,loaded true) (set ,state (do ,;forms))))))))
# janetc has no runtime eval; a macro body already runs at compile time, so the form is
# evaluated by expanding a fresh local macro whose body it is.
(defmacro comptime [x]
  (def m (gensym))
  ~(do (defmacro ,m [] ,x) (,m)))
(defmacro compwhen [cnd & body]
  (def m (gensym))
  ~(upscope (defmacro ,m [] (if ,cnd '(upscope ,;body))) (,m)))
(defmacro ev/with-deadline [sec & body]
  (def f (gensym))
  ~(let [,f (coro ,;body)]
     (ev/deadline ,sec nil ,f)
     (resume ,f)))
(defn any? [x]
  (var res nil)
  (loop [v :in x :until res] (set res v))
  res)
# Needs tuple/type, tuple/setmap and tuple/sourcemap from the runtime.
(defn keep-syntax [before after]
  (if (and (= :tuple (type before)) (= :tuple (type after)))
    (do
      (def res (if (= :parens (tuple/type before)) (tuple/slice after) (tuple/brackets ;after)))
      (tuple/setmap res ;(tuple/sourcemap before)))
    after))
(defn keep-syntax! [before after]
  (keep-syntax before (if (= :array (type after)) (tuple/slice after) after)))
(defn thaw-keep-keys [ds]
  (case (type ds)
    :array (map thaw-keep-keys ds)
    :tuple (map thaw-keep-keys ds)
    :table (do (def t @{}) (eachp [k v] (table/proto-flatten ds) (put t k (thaw-keep-keys v))) t)
    :struct (do (def t @{}) (eachp [k v] (struct/proto-flatten ds) (put t k (thaw-keep-keys v))) t)
    :string (buffer ds)
    ds))
(defn even? [x] (= 0 (compare 0 (mod x 2))))
(defn odd? [x] (= 0 (compare 1 (mod x 2))))

# ---- ev/go-gather (boot.janet) ---------------------------------------------------------
# Each thunk runs as a task supervised by one channel; when one fails, the others are
# cancelled with "sibling canceled" and the failure propagates. If the gathering fiber is
# itself cancelled, the children get "parent canceled".
(defn- gather-cancel-all [chan fibers reason]
  (each f fibers (ev/cancel f reason))
  (let [n (length fibers)]
    (table/clear fibers)
    (repeat n (ev/take chan))))
(defn- gather-wait-for-fibers [chan fibers]
  (defer (gather-cancel-all chan fibers "parent canceled")
    (repeat (length fibers)
      (def [sig fiber] (ev/take chan))
      (if (= sig :ok)
        (put fibers fiber nil)
        (do
          (gather-cancel-all chan fibers "sibling canceled")
          (propagate (fiber/last-value fiber) fiber))))))
(defn ev/go-gather [thunks]
  (def fset @{})
  (def chan (ev/chan))
  (def results @[])
  (each thunk thunks
    (def ftemp (ev/go thunk nil chan))
    (array/push results ftemp)
    (put fset ftemp ftemp))
  (gather-wait-for-fibers chan fset)
  (for i 0 (length results)
    (set (results i) (fiber/last-value (in results i))))
  results)
(defmacro ev/gather [& bodies]
  ~(ev/go-gather ,(seq [body :in bodies] ~(fn [] ,body))))
# ---- images --------------------------------------------------------------------------
# make-image-dict and load-image-dict are runtime tables holding every core and used
# prelude function under its Janet name (runtime.sls, the core registry).
(defn make-image [env] (marshal env make-image-dict))
(defn load-image [image] (unmarshal image load-image-dict))
# ---- runtime macro expansion ---------------------------------------------------------
# A compiled program has no compile-time environment, so `macex1` finds macros in two places:
# `dyn`, which reports the program's own and prelude `defmacro`s as @{:macro true :value f}
# (the compiler registers them only when the program mentions macex or macex1), and the
# table below of core macros that janetc otherwise expands inside the compiler. These are
# ports of the boot.janet definitions.
(defn- macex-cond [& clauses]
  (defn aux [i]
    (def restlen (- (length clauses) i))
    (if (= restlen 0) nil
      (if (= restlen 1) (in clauses i)
        (tuple 'if (in clauses i) (in clauses (+ i 1)) (aux (+ i 2))))))
  (aux 0))
(defn- macex-and [& forms]
  (var ret true)
  (def len (length forms))
  (var i len)
  (while (> i 0)
    (-- i)
    (def v (in forms i))
    (set ret (if (= i (- len 1))
               v
               (if (idempotent? v)
                 ['if v ret v]
                 (do (def s (gensym)) ['if ['def s v] ret s])))))
  ret)
(defn- macex-or [& forms]
  (def len (length forms))
  (var i (- len 1))
  (var ret (get forms i))
  (while (> i 0)
    (-- i)
    (def fi (in forms i))
    (set ret (if (idempotent? fi)
               (tuple 'if fi fi ret)
               (do (def $fi (gensym))
                 (tuple 'do (tuple 'def $fi fi) (tuple 'if $fi $fi ret))))))
  ret)
(defn- macex-let [bindings & body]
  (if (odd? (length bindings)) (error "expected even number of bindings to let"))
  (def len (length bindings))
  (var i 0)
  (var accum @['do])
  (while (< i len)
    (array/push accum (tuple 'def (in bindings i) (in bindings (+ i 1))))
    (+= i 2))
  (array/concat accum body)
  (tuple/slice accum 0))
(defn- macex-thread [last?]
  (fn [x & forms]
    (defn fop [prev n]
      (def [h t] (if (= :tuple (type n)) [(in n 0) (array/slice n 1)] [n @[]]))
      (keep-syntax! n (if last? (array/concat @[h] t @[prev]) (array/concat @[h prev] t))))
    (reduce fop x forms)))
# Defined with macex1 and macex in one group of defns, as they call each other.
(defn- macex-core-macro [h]
  (case h
    'short-fn macex-short-fn
    'when (fn [condition & body] ~(if ,condition (do ,;body)))
    'unless (fn [condition & body] ~(if ,condition nil (do ,;body)))
    'cond macex-cond
    'and macex-and
    'or macex-or
    'let macex-let
    'comment (fn [&] nil)
    '-> (macex-thread false)
    '->> (macex-thread true)
    'import macex-import))
(defn- macex-import [path & args]
  (assertf (even? (length args)) "args should have even length: %n" args)
  (def argm
    (mapcat (fn [[k v]]
              (assertf (keyword? k) "expected keyword, got %s: %n" (type k) k)
              [k (case k :as (string v) :only ~(quote ,v) v)])
            (partition 2 args)))
  (tuple import* (string path) ;argm))
(defn- macex-short-fn [arg &opt name]
  (var max-param-seen -1)
  (var vararg false)
  (defn saw-special-arg [num] (set max-param-seen (max max-param-seen num)))
  (def prefix (gensym))
  (defn on-binding [x]
    (if (string/has-prefix? '$ x)
      (cond
        (= '$ x) (do (saw-special-arg 0) (symbol prefix '$0))
        (= '$& x) (do (set vararg true) (symbol prefix x))
        (do
          (def num (scan-number (string/slice x 1)))
          (if num
            (do
              (assertf (nat? num) "expected indexed parameter, got %s" x)
              (assertf (<= num 9999) "too many short-fn parameters (%s)" x)
              (saw-special-arg num)
              (symbol prefix x))
            x)))
      x))
  (def expanded (macex arg on-binding))
  (def name-splice (if name [name] [:short-fn]))
  (def fn-args (seq [i :range [0 (+ 1 max-param-seen)]] (symbol prefix '$ i)))
  ~(fn ,;name-splice [,;fn-args ,;(if vararg ['& (symbol prefix '$&)] [])] ,expanded))
(defn macex1 [x &opt on-binding]
  (when on-binding
    (when (symbol? x)
      (break (on-binding x))))
  (defn recur [y] (macex1 y on-binding))
  (defn dotable [t on-value]
    (def newt @{})
    (eachp [k v] t (put newt (recur k) (on-value v)))
    newt)
  (defn expand-bindings [x]
    (case (type x)
      :array (map expand-bindings x)
      :tuple (keep-syntax! x (map expand-bindings x))
      :table (dotable x expand-bindings)
      :struct (table/to-struct (dotable x expand-bindings))
      (recur x)))
  (defn expanddef [t]
    (def last (in t (- (length t) 1)))
    (def bound (in t 1))
    (keep-syntax! t (array/concat @[(in t 0) (expand-bindings bound)]
                                  (tuple/slice t 2 -2)
                                  @[(recur last)])))
  (defn expandall [t]
    (def args (map recur (tuple/slice t 1)))
    (tuple (in t 0) ;args))
  (defn expandfn [t]
    (def t1 (in t 1))
    (if (symbol? t1)
      (keep-syntax t (tuple 'fn t1 (in t 2) ;(map recur (tuple/slice t 3))))
      (keep-syntax t (tuple 'fn t1 ;(map recur (tuple/slice t 2))))))
  (defn expandqq [t]
    (defn qq [x]
      (case (type x)
        :tuple (if (= :brackets (tuple/type x))
                 ~[,;(map qq x)]
                 (do
                   (def x0 (get x 0))
                   (if (= 'unquote x0)
                     (tuple x0 (recur (get x 1)))
                     (tuple/slice (map qq x)))))
        :array (map qq x)
        :table (table ;(map qq (kvs x)))
        :struct (struct ;(map qq (kvs x)))
        x))
    (tuple (in t 0) (qq (in t 1))))
  (def specs
    {'set expanddef 'def expanddef 'do expandall 'fn expandfn 'if expandall
     'quote identity 'quasiquote expandqq 'var expanddef 'while expandall
     'break expandall 'upscope expandall})
  (defn dotup [t]
    (if (= 0 (length t)) (break ()))
    (def h (in t 0))
    (def s (in specs h))
    (def entry (or (dyn h) {}))
    (def m (do (def r (get entry :ref)) (if r (in r 0) (get entry :value))))
    (def m? (in entry :macro))
    (def core (macex-core-macro h))
    (cond
      s (keep-syntax t (s t))
      m? (do (setdyn :macro-form t) (m ;(tuple/slice t 1)))
      core (do (setdyn :macro-form t) (core ;(tuple/slice t 1)))
      (keep-syntax! t (map recur t))))
  (case (type x)
    :tuple (if (= (tuple/type x) :brackets)
             (tuple/brackets ;(map recur x))
             (dotup x))
    :array (map recur x)
    :struct (table/to-struct (dotable x recur))
    :table (dotable x recur)
    x))
(defn macex [x &opt on-binding]
  (var previous x)
  (var current (macex1 x on-binding))
  (var counter 0)
  (while (deep-not= current previous)
    (if (> (++ counter) 200)
      (error "macro expansion too nested"))
    (set previous current)
    (set current (macex1 current on-binding)))
  current)
# boot.janet's quit. A compiled program has no run-context reading the :exit binding between
# top-level forms, so here it only sets the bindings, as quit does outside a run-context.
(defn quit [&opt value]
  (setdyn :exit true)
  (setdyn :exit-value value)
  nil)

# boot.janet: dynamically created global bindings, visible to eval and dyn.
(defn defglobal
  "Dynamically create a global def."
  [name value]
  (def name* (symbol name))
  (setdyn name* @{:value value})
  nil)

(defn varglobal
  "Dynamically create a global var."
  [name init]
  (def name* (symbol name))
  (setdyn name* @{:ref @[init]})
  nil)
