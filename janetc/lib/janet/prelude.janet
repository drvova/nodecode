# Prelude: the part of Janet's boot.janet that janetc provides in Janet itself.
#
# The compiler splices in only the definitions a program refers to (directly or through
# other prelude definitions), so an unused helper costs nothing. As boot.janet, compiled before
# the program exists, this file means Janet's own definitions by every name it uses, whatever
# the program defines (core-sym in lib/janetc/lower.sls). In a macro's template a plain symbol
# is resolved where the macro is used, so it means the program's definition if there is one:
# templates unquote functions and macros (`,error`, `(as-macro ,let ...)`) wherever boot.janet
# does, and leave plain only what boot.janet leaves plain. as-macro itself is such a plain name;
# where boot.janet's template has no macro, `(%%core defmacro ...)` calls what janetc lowers
# itself. Semantics follow boot.janet of Janet 1.43; dictionaries are walked with `eachk`/`eachp` rather than `next`.

# ---- predicates ----------------------------------------------------------------------
(defn true? [x] (= x true))
(defn false? [x] (= x false))
(defn boolean? [x] (= (type x) :boolean))
(defn one? [x] (= x 1))
(defn truthy? [x] (if x true false))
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
# As boot.janet: no functions gives nil.
(defn comp [& functions]
  (case (length functions)
    0 nil
    1 (in functions 0)
    (do
      (def fs (reverse functions))
      (fn :comp [& args]
        (var r (apply (in fs 0) args))
        (def last-i (- (length fs) 1))
        (for i 1 last-i (set r ((in fs i) r)))
        (%%tail ((in fs last-i) r))))))
(defn complement [f] (fn :complement [x] (not (f x))))
(defn partial [f & more]
  (if (zero? (length more)) f (fn :partial [& r] (%%tail (f ;more ;r)))))
(defn juxt* [& funs]
  (fn :juxt* [& args]
    (def ret @[])
    (each f funs (array/push ret (apply f args)))
    (tuple ;ret)))

# ---- searching -----------------------------------------------------------------------
(defn find-index [pred x &opt dflt]
  (var ret dflt)
  (if (fiber? x)
    (each v x (when (pred v) (set ret 0) (break)))
    (eachk k x (when (pred (in x k)) (set ret k) (break))))
  ret)
(defn find [pred x &opt dflt]
  (var ret dflt)
  (each item x (when (pred item) (set ret item) (break)))
  ret)
(defn index-of [val x &opt dflt]
  (var ret dflt)
  (if (fiber? x)
    (each v x (when (= v val) (set ret 0) (break)))
    (eachk k x (when (= (in x k) val) (set ret k) (break))))
  ret)
(defn some [pred ind & inds]
  (var res nil)
  (if (empty? inds)
    (each x ind (def r (pred x)) (when r (set res r) (break)))
    (janetc/map-n pred ind inds (fn [r] (if r (set res r)))))
  res)
(defn every? [ind]
  (var res true)
  (each x ind (set res x) (unless x (break)))
  res)
(defn all [pred ind & inds]
  # true, not the last result, when every one is truthy.
  (var res true)
  (if (empty? inds)
    (each x ind (def r (pred x)) (unless r (set res r) (break)))
    (janetc/map-n pred ind inds (fn [r] (if r nil (do (set res r) true)))))
  res)
(defn count [pred x & xs]
  (var res 0)
  (if (empty? xs)
    (each v x (when (pred v) (++ res)))
    (janetc/map-n pred x xs (fn [r] (if r (++ res)) nil)))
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
# The length is that before pred is called, which may change ind.
(defn- until-index [pred ind]
  (def len (length ind))
  (find-index pred ind len))
(defn take-until [pred ind]
  (cond
    (indexed? ind) (tuple/slice ind 0 (until-index pred ind))
    (bytes? ind) (string/slice ind 0 (until-index pred ind))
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
    (indexed? ind) (tuple/slice ind (until-index pred ind))
    (bytes? ind) (string/slice ind (until-index pred ind))
    (struct? ind) (drop-until-dict struct/to-table pred ind)
    (table? ind) (drop-until-dict table/clone pred ind)
    (do
      (find pred ind)
      ind)))
(defn drop-while [pred ind] (drop-until (complement pred) ind))
(defn- partition-slice [f n ind]
  (var [start end] [0 n])
  (def len (length ind))
  (def parts (div len n))
  (def ret (array/new-filled parts))
  (for k 0 parts
    (put ret k (f ind start end))
    (set start end)
    (+= end n))
  (if (< start len) (array/push ret (f ind start)))
  ret)
(defn partition [n x]
  (cond
    (indexed? x) (partition-slice tuple/slice n x)
    (bytes? x) (partition-slice string/slice n x)
    (partition-slice tuple/slice n (values x))))

# ---- building collections ------------------------------------------------------------
(defn mapcat [f ind & inds]
  (def res @[])
  (if (empty? inds)
    (each x ind (array/concat res (f x)))
    (janetc/map-n f ind inds (fn [x] (array/concat res x) nil)))
  res)
(defn keep [pred ind & inds]
  (def res @[])
  (defn add [y] (if y (array/push res y)) nil)
  (if (empty? inds)
    (each x ind (add (pred x)))
    (janetc/map-n pred ind inds add))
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
  (janetc/map-n (fn [k v] (put res k v) nil) ks [vs] identity)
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
  (each d dicts (janetc/dict-into tab d))
  tab)
(defn merge [& dicts]
  (def container @{})
  (each d dicts (janetc/dict-into container d))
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
(defn sort-by [f x] (sort x (fn :sort-by-comp [i j] (< (f i) (f j)))))
(defn sorted-by [f ind] (sorted ind (fn :sorted-by-comp [x y] (< (f x) (f y)))))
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
    (/ (sum x) (length x))
    (do
      (var accum 0)
      (var total 0)
      (each v x (+= accum v) (++ total))
      (/ accum total))))
(defn product [xs]
  (var acc 1)
  (each x xs (set acc (* acc x)))
  acc)
(defn geomean [xs]
  (var acc 0)
  (var total 0)
  (each x xs (+= acc (math/log x)) (++ total))
  (math/exp (/ acc (if (lengthable? xs) (length xs) total))))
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
(defn- freeze-dict [x]
  (def temp-tab @{})
  (eachp [k v] x
    (def kk (freeze k))
    (def vv (freeze v))
    (def old (get temp-tab kk))
    (put temp-tab kk (if (= nil old) vv (max vv old))))
  (table/to-struct temp-tab (freeze (getproto x))))
(defn freeze [x]
  (case (type x)
    :array (tuple ;(map freeze x))
    :tuple (tuple ;(map freeze x))
    # boot.janet: keys that freeze to the same value keep the largest value, so the result
    # does not depend on iteration order (issue #1535); the prototype is frozen and kept.
    :table (freeze-dict x)
    :struct (freeze-dict x)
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
(defmacro when-let [bindings & body] ~(as-macro ,if-let ,bindings (do ,;body)))
(defmacro if-not [condition then &opt else] ~(if ,condition ,else ,then))
(defmacro assert [x &opt err]
  (def v (gensym))
  ~(do (def ,v ,x) (if ,v ,v (,error ,(if err err (string/format "assert failure in %j" x))))))
(defmacro default [sym val] ~(def ,sym :shadow (if (,= nil ,sym) ,val ,sym)))
(defmacro with-syms [syms & body]
  (def bs @[])
  (for i 0 (length syms) (array/push bs (in syms i) ~(,gensym)))
  ~(let [,;bs] ,;body))
# defer, edefer, with, with-dyns, with-vars, prompt and protect are boot.janet's: the body runs
# in a fiber, so a user signal (return, for one) runs the cleanup too, a break leaves only the
# body, and the fiber's named function shows in a stack trace. The functions are also what
# macex gives (macex-boot-macros).
(defn- macex-defer-impl [name form body]
  (def f (gensym))
  (def r (gensym))
  ~(do
     (def ,f (,fiber/new (fn ,name [] ,;body) :ti))
     (def ,r (,resume ,f))
     ,form
     (if (= (,fiber/status ,f) :dead)
       ,r
       (,propagate ,r ,f))))
(defn- macex-edefer [form & body]
  (def f (gensym))
  (def r (gensym))
  ~(do
     (def ,f (,fiber/new (fn :edefer [] ,;body) :ti))
     (def ,r (,resume ,f))
     (if (= (,fiber/status ,f) :dead)
       ,r
       (do ,form (,propagate ,r ,f)))))
(defn- macex-prompt [tag & body]
  (def res (gensym))
  (def target (gensym))
  (def payload (gensym))
  (def fib (gensym))
  ~(do
     (def ,fib (,fiber/new (fn :prompt [] [,tag (do ,;body)]) :i0))
     (def ,res (,resume ,fib))
     (def [,target ,payload] ,res)
     (if (,= ,tag ,target)
       ,payload
       (,propagate ,res ,fib))))
(defn- macex-with [[binding ctor dtor] & body]
  ~(do
     (def ,binding ,ctor)
     ,(macex-defer-impl :with [(or dtor :close) binding] body)))
(defn- macex-with-dyns [bindings & body]
  (def dyn-forms
    (seq [i :range [0 (length bindings) 2]]
      ~(setdyn ,(bindings i) ,(bindings (+ i 1)))))
  ~(,resume (,fiber/new (fn :with-dyns [] ,;dyn-forms ,;body) :p)))
(defn- macex-with-vars [vars & body]
  (def len (length vars))
  (unless (even? len) (error "expected even number of argument to vars"))
  (def temp (seq [i :range [0 len 2]] (gensym)))
  (def saveold (seq [i :range [0 len 2]] ['def (temp (/ i 2)) (vars i)]))
  (def setnew (seq [i :range [0 len 2]] ['set (vars i) (vars (+ i 1))]))
  (def restoreold (seq [i :range [0 len 2]] ['set (vars i) (temp (/ i 2))]))
  (def ret (gensym))
  (def f (gensym))
  ~(do
     ,;saveold
     (def ,f (,fiber/new (fn :with-vars [] ,;setnew ,;body) :ti))
     (def ,ret (,resume ,f))
     ,;restoreold
     (if (= (,fiber/status ,f) :dead) ,ret (,propagate ,ret ,f))))
(defn- macex-protect [& body]
  (let [f (gensym) r (gensym)]
    ~(let [,f (,fiber/new (fn :protect [] ,;body) :ie)
           ,r (,resume ,f)]
       [(,not= :error (,fiber/status ,f)) ,r])))
(defmacro defer [form & body] (macex-defer-impl :defer form body))
(defmacro edefer [form & body] (macex-edefer form ;body))
(defmacro with [bindings & body] (macex-with bindings ;body))
(defmacro with-dyns [bindings & body] (macex-with-dyns bindings ;body))
(defmacro with-vars [vars & body] (macex-with-vars vars ;body))
(defmacro prompt [tag & body] (macex-prompt tag ;body))
(defmacro protect [& body] (macex-protect ;body))
(defmacro forv [i start stop & body]
  (def end (gensym))
  ~(do (var ,i ,start) (def ,end ,stop) (while (,< ,i ,end) ,;body (set ,i (,+ ,i 1)))))
(defmacro forever [& body] ~(while true ,;body))
(defmacro juxt [& funs]
  (def parts @[])
  (def args (gensym))
  (each f funs (array/push parts ~(,apply ,f ,args)))
  ~(fn :juxt [& ,args] (tuple ,;parts)))
# Needs tuple/type, tuple/setmap and tuple/sourcemap from the runtime.
(defn keep-syntax [before after]
  (if (and (= :tuple (type before)) (= :tuple (type after)))
    (do
      (def res (if (= :parens (tuple/type before)) (tuple/slice after) (tuple/brackets ;after)))
      (tuple/setmap res ;(tuple/sourcemap before)))
    after))
(defn keep-syntax! [before after]
  (keep-syntax before (if (= :array (type after)) (tuple/slice after) after)))
# As boot.janet, any falsey step (false as well as nil) stops the pipeline.
(defmacro -?> [x & forms]
  (var acc x)
  (each n forms
    (def s (gensym))
    (def [h t] (if (= :tuple (type n)) [(in n 0) (tuple/slice n 1)] [n []]))
    (set acc ~(as-macro ,let [,s ,acc] (if ,s ,(keep-syntax! n [h s ;t])))))
  acc)
(defmacro -?>> [x & forms]
  (var acc x)
  (each n forms
    (def s (gensym))
    (def [h t] (if (= :tuple (type n)) [(in n 0) (tuple/slice n 1)] [n []]))
    (set acc ~(as-macro ,let [,s ,acc] (if ,s ,(keep-syntax! n [h ;t s])))))
  acc)

# ---- control and walking -----------------------------------------------------------
(defmacro label [name & body]
  ~(do (def ,name @"") ,(macex-prompt name ;body)))
(defn return [to &opt value] (signal 0 [to value]))
(defn postwalk [f form] (%%tail (f (walk (fn [x] (postwalk f x)) form))))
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
  ~(do (def ,accum @{}) (as-macro ,loop ,head (,put ,accum ,key-body (do ,;value-body))) ,accum))
(defmacro catseq [head & body]
  (def accum (gensym))
  ~(do (def ,accum @[]) (as-macro ,loop ,head (,array/concat ,accum (do ,;body))) ,accum))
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
(defn- macex-tracev [x]
  (def [l c] (tuple/sourcemap (dyn :macro-form ())))
  (def cf (dyn :current-file))
  (def fmt-1 (if cf (string/format "trace [%s]" cf) "trace"))
  (def fmt-2 (if (or (neg? l) (neg? c)) ":" (string/format " on line %d, column %d:" l c)))
  (def fmt (string fmt-1 fmt-2 " %j is "))
  (def s (gensym))
  ~(upscope
     (def ,s ,x)
     (,eprinf ,fmt ',x)
     (,eprintf (,dyn :pretty-format "%q") ,s)
     ,s))
(defmacro tracev [x] (macex-tracev x))
# janetc has no VM frames and no runtime compiler. debug/stack returns the frames of natively
# compiled functions, read from the fiber's continuation when it is called (nothing is recorded
# on the call path): :name, :locals (the variables live at the frame's call, and constant
# locals), :function when found, :tail and, for the program's own functions, :source,
# :source-line and :source-column (the call's position), innermost first. A top-level form's
# frame is named thunk, as in Janet.
# compile, eval and friends belong to janetc's opt-in eval mode (lib/janetc/lower.sls).

# ---- more boot.janet macros and functions -------------------------------------------
# janet/version is the Janet release whose semantics janetc follows (src/conf/janetconf.h);
# janet/build names the implementation in place of a git commit.
(def janet/version "1.43.1")
(def janet/build "janetc")
# Dynamic binding names, as defdyn makes them.
(def *lint-warn* :dyn :lint-warn)
(def *out* :dyn :out)
(def *err* :dyn :err)
(def *err-color* :dyn :err-color)
(def *executable* :dyn :executable)
(def *current-file* :dyn :current-file)
(def *debug* :dyn :debug)
(def *macro-lints* :dyn :macro-lints)
(def *macro-form* :dyn :macro-form)
(def *redef* :dyn :redef)
(def *exit* :dyn :exit)
(def *exit-value* :dyn :exit-value)
(def *task-id* :dyn :task-id)
(def *optimize* :dyn :optimize)
(def *lint-error* :dyn :lint-error)
(def *lint-levels* :dyn :lint-levels)
(def *defdyn-prefix* :dyn :defdyn-prefix)
(def *syspath* :dyn :syspath)
(def *module-cache* :dyn :module-cache)
(def *module-loading* :dyn :module-loading)
(def *module-make-env* :dyn :module-make-env)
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
(defmacro chr [c]
  (unless (and (string? c) (= (length c) 1))
    (error (string/format "expected string of length 1, got %v" c)))
  (in c 0))
(defmacro assertf [x fmt & args]
  (def v (gensym))
  ~(do (def ,v ,x) (if ,v ,v (,errorf ,fmt ,;args))))
(defmacro when-with [[binding ctor dtor] & body]
  ~(as-macro ,if-let [,binding ,ctor] ,(macex-defer-impl :when-with [(or dtor :close) binding] body)))
(defmacro if-with [[binding ctor dtor] truthy &opt falsey]
  ~(as-macro ,if-let [,binding ,ctor] ,(macex-defer-impl :if-with [(or dtor :close) binding] [truthy]) ,falsey))
(defmacro with-env [env & body]
  ~(,resume (,fiber/new (fn :with-env [] ,;body) "" ,env)))
(defmacro delay [& forms]
  (def state (gensym))
  (def loaded (gensym))
  ~((fn :delay []
      (var ,state nil)
      (var ,loaded nil)
      (fn []
        (if ,loaded
          ,state
          (do (set ,loaded true) (set ,state (do ,;forms))))))))
(defmacro ev/with-deadline [sec & body]
  (def f (gensym))
  ~(as-macro ,let [,f (as-macro ,coro ,;body)]
     (,ev/deadline ,sec nil ,f)
     (,resume ,f)))
(defmacro %= [x & ns] ~(set ,x (,% ,x ,;ns)))
(defmacro toggle [value] ~(set ,value (,not ,value)))
(defmacro fiber-fn [flags & body] ~(,fiber/new (fn :fiber-fn [] ,;body) ,flags))
(defmacro defdyn [alias & more]
  (assert (symbol? alias) "alias must be a symbol")
  (assert (> (length alias) 2) "name must have leading and trailing '*' characters")
  (assert (and (string/has-prefix? "*" alias) (string/has-suffix? "*" alias)) "name must have leading and trailing '*' characters")
  (def prefix (dyn :defdyn-prefix))
  (def kw (keyword prefix (slice alias 1 -2)))
  ~(def ,alias :dyn ,;more ,kw))
# boot.janet's defn and the parts of its varfn, for varfn and macex.
(defn- macex-defn [name & more]
  (def len (length more))
  (def modifiers @[])
  (var docstr "")
  (defn fstart [i]
    (def ith (in more i))
    (def t (type ith))
    (if (= t :tuple)
      i
      (do
        (if (= t :string) (set docstr ith) (array/push modifiers ith))
        (if (< i len) (fstart (+ i 1))))))
  (def start (fstart 0))
  (def args (in more start))
  (var index 0)
  (def arglen (length args))
  (def buf (buffer "(" name))
  (while (< index arglen)
    (buffer/push-string buf " ")
    (buffer/format buf "%j" (in args index))
    (set index (+ index 1)))
  (array/push modifiers (string buf ")\n\n" docstr))
  (if (dyn :debug) (array/push modifiers {:source-form (dyn :macro-form)}))
  ~(def ,name ,;modifiers (fn ,name ,;(tuple/slice more start))))
(defn- macex-varfn [name & body]
  (def expansion (macex-defn name ;body))
  (def fbody (last expansion))
  (def modifiers (tuple/slice expansion 2 -2))
  (def metadata @{})
  (each m modifiers
    (cond
      (keyword? m) (put metadata m true)
      (string? m) (put metadata :doc m)
      (dictionary? m) (merge-into metadata m)
      (error (string "invalid metadata " m))))
  [name fbody metadata])
# As boot.janet: rebinds the function in the environment's entry as the form runs. The
# forms after it see the name as a var (lower.sls, after-varfns).
(defmacro varfn [name & body]
  (def [_ fbody metadata] (macex-varfn name ;body))
  (def entry (gensym))
  (def old-entry (gensym))
  (def f (gensym))
  ~(as-macro ,let [,old-entry (,dyn ',name)]
     (def ,entry (as-macro ,or ,old-entry @{:ref @[nil]}))
     (,setdyn ',name ,entry)
     (def ,f ,fbody)
     (,put-in ,entry [:ref 0] ,f)
     (,merge-into ,entry ',metadata)
     ,f))
(defmacro ev/with-lock [lock & body]
  (def l (gensym))
  ~(do (def ,l ,lock) (,ev/acquire-lock ,l) (defer (,ev/release-lock ,l) ,;body)))
(defmacro ev/with-rlock [lock & body]
  (def l (gensym))
  ~(do (def ,l ,lock) (,ev/acquire-rlock ,l) (defer (,ev/release-rlock ,l) ,;body)))
(defmacro ev/with-wlock [lock & body]
  (def l (gensym))
  ~(do (def ,l ,lock) (,ev/acquire-wlock ,l) (defer (,ev/release-wlock ,l) ,;body)))
(def *args* :dyn :args)
(def *doc-color* :dyn :doc-color)
(def *doc-width* :dyn :doc-width)
(def *ffi-context* :dyn :ffi-context)
(def *flychecking* :dyn :flychecking)
(def *module-loaders* :dyn :module-loaders)
(def *module-paths* :dyn :module-paths)
(def *peg-grammar* :dyn :peg-grammar)
(def *pretty-format* :dyn :pretty-format)
(def *profilepath* :dyn :profilepath)
(def *repl-prompt* :dyn :repl-prompt)
(defn getline [& args]
  # corelib.c janet_core_getline: a passed prompt or buffer is checked even when nil.
  # As janet_dynfile: a binding that is not a file falls back to the standard stream.
  (def inf (let [x (dyn :in)] (if (= (type x) :core/file) x stdin)))
  (def outf (let [x (dyn :out)] (if (= (type x) :core/file) x stdout)))
  (def n (length args))
  (when (> n 3) (errorf "arity mismatch, expected at most 3, got %d" n))
  (def buf (if (>= n 2)
             (let [b (in args 1)]
               (unless (buffer? b) (errorf "bad slot #1, expected buffer, got %v" b))
               b)
             (buffer/new 10)))
  (when (>= n 1)
    (def prmpt (in args 0))
    (unless (string? prmpt) (errorf "bad slot #0, expected string, got %v" prmpt))
    # shell.c, whose getline janet's own program has: only a terminal gets the prompt.
    (when (os/isatty stdin)
      (file/write outf prmpt)
      (file/flush outf)))
  (buffer/clear buf)
  # The line editor of janetc's janet program: a line, nil at the end of input, :cancel, or
  # false where it cannot be used.
  (def line (if-let [edit (dyn :janetc-line-editor)] (edit (or (get args 0) "") (get args 2)) false))
  (case line
    :cancel (break line)
    nil (break buf)
    false (forever
            (def c (file/read inf 1))
            (if (or (nil? c) (empty? c)) (break))
            (buffer/push buf c)
            (if (= (in c 0) 10) (break)))
    (buffer/push buf line))
  buf)
(defn bad-parse [p where]
  (def ec (dyn *err-color*))
  (def [line col] (:where p))
  (eprint (if ec "\e[31m" "") where ":" line ":" col ": parse error: " (:error p) (if ec "\e[0m"))
  (eflush))
(defn warn-compile [msg level where &opt line col]
  (def ec (dyn *err-color*))
  (eprin (if ec "\e[33m" "") where ":" line ":" col ": compile warning (" level "): ")
  (eprint msg (if ec "\e[0m"))
  (eflush))
(defn bad-compile [msg macrof where &opt line col]
  (def ec (dyn *err-color*))
  (eprin (if ec "\e[31m" "") where ":" line ":" col ": compile error: ")
  (if macrof
    (debug/stacktrace macrof msg "")
    (eprint msg (if ec "\e[0m")))
  (eflush))
(defn merge-module [target source &opt prefix export only]
  (def only-set (if only (invert only)))
  (loop [[k v] :pairs source :when (symbol? k) :when (not (v :private)) :when (or (not only) (in only-set k))]
    (def newv (table/setproto @{:private (not export)} v))
    (put target (symbol prefix k) newv))
  target)
(defn- env-walk [pred &opt env local]
  (default env (fiber/getenv (fiber/current)))
  (def envs @[])
  (do (var e env) (while e (array/push envs e) (set e (table/getproto e)) (if local (break))))
  (def ret-set @{})
  (loop [envi :in envs k :keys envi :when (pred k)] (put ret-set k true))
  (sort (keys ret-set)))
(defn all-bindings [&opt env local] (env-walk symbol? env local))
(defn all-dynamics [&opt env local] (env-walk keyword? env local))
(defn any? [x]
  (var res nil)
  (loop [v :in x :until res] (set res v))
  res)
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
  ~(,ev/go-gather ,(seq [body :in bodies] ~(fn :ev/gather [] ,body))))
# ---- images --------------------------------------------------------------------------
# make-image-dict and load-image-dict are runtime tables holding every core and used
# prelude function under its Janet name (runtime.sls, the core registry).
(defn make-image [env] (marshal env make-image-dict))
(defn load-image [image] (unmarshal image load-image-dict))
# ---- run-context (boot.janet) --------------------------------------------------------
# These are boot.janet's own definitions over parser/*, compile and fibers. The forms of a
# program compiled ahead of time are not run by run-context; lib/janetc/lower.sls says where
# they look for the :exit binding that quit sets (exit-check).
(def- lint-levels
  {:none 0
   :relaxed 1
   :normal 2
   :strict 3
   :all math/inf})
(defn run-context
  [opts]

  (def {:env env
        :chunks chunks
        :on-status onstatus
        :on-compile-error on-compile-error
        :on-compile-warning on-compile-warning
        :on-parse-error on-parse-error
        :fiber-flags guard
        :evaluator evaluator
        :source default-where
        :parser parser
        :read read
        :expander expand} opts)
  (default env (or (fiber/getenv (fiber/current)) @{}))
  (default chunks (fn chunks [buf p] (getline "" buf env)))
  (default onstatus debug/stacktrace)
  (default on-compile-error bad-compile)
  (default on-compile-warning warn-compile)
  (default on-parse-error bad-parse)
  (default evaluator (fn evaluate [x &] (%%tail (x))))
  (default default-where :<anonymous>)
  (default guard :ydt)

  (var where default-where)

  (if (string? where)
    (put env *current-file* where))

  # Evaluate 1 source form in a protected manner
  (def lints @[])
  (defn eval1 [source &opt l c]
    (def source (if expand (expand source) source))
    (var good true)
    (var resumeval nil)
    (def f
      (fiber/new
        (fn :compile-and-lint []
          (array/clear lints)
          (def res (compile source env where lints))
          (when (next lints)
            # Convert lint levels to numbers.
            (def levels (get env *lint-levels* lint-levels))
            (def lint-error (get env *lint-error*))
            (def lint-warning (get env *lint-warn*))
            (def lint-error (or (get levels lint-error lint-error) 0))
            (def lint-warning (or (get levels lint-warning lint-warning) 2))
            (each [level line col msg] (distinct lints) # some macros might cause code to be duplicated. Avoid repeated messages.
              (def lvl (get lint-levels level 0))
              (cond
                (<= lvl lint-error) (do
                                      (set good false)
                                      (on-compile-error msg nil where (or line l) (or col c)))
                (<= lvl lint-warning) (on-compile-warning msg level where (or line l) (or col c)))))
          (when good
            (if (= (type res) :function)
              (%%tail (evaluator res source env where))
              (do
                (set good false)
                (def {:error err :line line :column column :fiber errf} res)
                (on-compile-error err errf where (or line l) (or column c))))))
        guard
        env))
    (while (fiber/can-resume? f)
      (def res (resume f resumeval))
      (when good (set resumeval (onstatus f res)))))

  # Reader version
  (when read
    (forever
      (if (in env :exit) (break))
      (eval1 (read env where)))
    (break (in env :exit-value env)))

  # The parser object
  (def p (or parser (parser/new)))
  (def p-consume (p :consume))
  (def p-produce (p :produce))
  (def p-status (p :status))
  (def p-has-more (p :has-more))

  (defn parse-err
    "Handle parser error in the correct environment"
    [p where]
    (def f (coro (on-parse-error p where)))
    (fiber/setenv f env)
    (resume f))

  (defn produce []
    (def tup (p-produce p true))
    [(in tup 0) ;(tuple/sourcemap tup)])

  # Loop
  (def buf @"")
  (var parser-not-done true)
  (while parser-not-done
    (if (env :exit) (break))
    (buffer/clear buf)
    (match (chunks buf p)
      :cancel
      (do
        # A :cancel chunk represents a cancelled form in the REPL, so reset.
        (:flush p)
        (buffer/clear buf))

      [:source new-where]
      (do
        (set where new-where)
        (if (string? new-where)
          (put env *current-file* new-where)))

      (do
        (var pindex 0)
        (def len (length buf))
        (when (= len 0)
          (:eof p)
          (set parser-not-done false))
        (while (> len pindex)
          (+= pindex (p-consume p buf pindex))
          (while (p-has-more p)
            (eval1 ;(produce))
            (if (env :exit) (break)))
          (when (= (p-status p) :error)
            (parse-err p where)
            (if (env :exit) (break)))))))

  # Check final parser state
  (unless (env :exit)
    (while (p-has-more p)
      (eval1 ;(produce))
      (if (env :exit) (break)))
    (when (= (p-status p) :error)
      (parse-err p where)))

  (put env :exit nil)
  (in env :exit-value env))
(defn quit [&opt value]
  (setdyn :exit true)
  (setdyn :exit-value value)
  nil)
(defn eval-string
  [str &opt env]
  (var ret nil)
  (each x (parse-all str) (set ret (eval x env)))
  ret)
(defn- fexists [path] (= :file (os/stat path :mode)))
# The dot functions of the debugger, which boot.janet takes out of its root environment.
(defn- .fiber
  []
  (dyn :fiber))
(defn- .signal
  []
  (dyn :signal))
(defn- .stack
  []
  (print)
  (with-dyns [*err-color* false] (debug/stacktrace (.fiber) (.signal) ""))
  (print))
(defn- .frame
  [&opt n]
  (def stack (debug/stack (.fiber)))
  (in stack (or n 0)))
(defn- .locals
  [&opt n]
  (get (.frame n) :locals))
(defn- .fn
  [&opt n]
  (in (.frame n) :function))
(defn- .slots
  [&opt n]
  (in (.frame n) :slots))
(defn- .slot
  [&opt nth frame-idx]
  (in (.slots frame-idx) (or nth 0)))
(defn- .disasm
  [&opt n]
  (def frame (.frame n))
  (def func (frame :function))
  (disasm func))
(defn- .bytecode
  [&opt n]
  ((.disasm n) :bytecode))
(defn- .ppasm
  [&opt n]
  (def frame (.frame n))
  (def func (frame :function))
  (def dasm (disasm func))
  (def bytecode (in dasm :bytecode))
  (def pc (frame :pc))
  (def sourcemap (in dasm :sourcemap))
  (var last-loc [-2 -2])
  (eprint "\n  signal:     " (.signal))
  (eprint "  status:     " (fiber/status (.fiber)))
  (eprint "  function:   " (get dasm :name "<anonymous>") " [" (in dasm :source "") "]")
  (when-let [constants (dasm :constants)]
    (eprintf "  constants:  %.4q" constants))
  (eprintf "  slots:      %.4q\n" (frame :slots))
  (when-let [src-path (in dasm :source)]
    (when (and (fexists src-path)
               sourcemap)
      (defn dump
        [src cur]
        (def offset 5)
        (def beg (max 1 (- cur offset)))
        (def lines (array/concat @[""] (string/split "\n" src)))
        (def end (min (+ cur offset) (length lines)))
        (def digits (inc (math/floor (math/log10 end))))
        (def fmt-str (string "%" digits "d: %s"))
        (for i beg end
          (eprin " ")
          (eprin (if (= i cur) "> " "  "))
          (eprintf fmt-str i (get lines i))))
      (let [[sl _] (sourcemap pc)]
        (dump (slurp src-path) sl)
        (eprint))))
  (def padding (string/repeat " " 20))
  (loop [i :range [0 (length bytecode)]
         :let [instr (bytecode i)]]
    (eprin (if (= (tuple/type instr) :brackets) "*" " "))
    (eprin (if (= i pc) "> " "  "))
    (eprinf "%.20s" (string (string/join (map string instr) " ") padding))
    (when sourcemap
      (let [[sl sc] (sourcemap i)
            loc [sl sc]]
        (when (not= loc last-loc)
          (set last-loc loc)
          (eprin " # line " sl ", column " sc))))
    (eprint))
  (eprint))
(defn- .breakall
  [&opt n]
  (def fun (.fn n))
  (def bytecode (.bytecode n))
  (forv i 0 (length bytecode)
    (debug/fbreak fun i))
  (eprint "set " (length bytecode) " breakpoints in " fun))
(defn- .clearall
  [&opt n]
  (def fun (.fn n))
  (def bytecode (.bytecode n))
  (forv i 0 (length bytecode)
    (debug/unfbreak fun i))
  (eprint "cleared " (length bytecode) " breakpoints in " fun))
(defn- .source
  [&opt n]
  (def frame (.frame n))
  (def s (frame :source))
  (def all-source (slurp s))
  (eprint "\n" all-source "\n"))
(defn- .break
  []
  (def frame (.frame))
  (def fun (frame :function))
  (def pc (frame :pc))
  (debug/fbreak fun pc)
  (eprint "set breakpoint in " fun " at pc=" pc))
(defn- .clear
  []
  (def frame (.frame))
  (def fun (frame :function))
  (def pc (frame :pc))
  (debug/unfbreak fun pc)
  (eprint "cleared breakpoint in " fun " at pc=" pc))
(defn- .next
  [&opt n]
  (var res nil)
  (forv i 0 (or n 1)
    (set res (resume (.fiber))))
  res)
(defn- .nextc
  [&opt n]
  (.clear)
  (.next n))
(defn- .step
  [&opt n]
  (var res nil)
  (forv i 0 (or n 1)
    (set res (debug/step (.fiber))))
  res)
(def debugger-env
  @{'.fiber @{:doc "(.fiber)\n\nGet the current fiber being debugged." :value .fiber}
    '.signal @{:doc "(.signal)\n\nGet the current signal being debugged." :value .signal}
    '.stack @{:doc "(.stack)\n\nPrint the current fiber stack." :value .stack}
    '.frame @{:doc "(.frame &opt n)\n\nShow a stack frame" :value .frame}
    '.locals @{:doc "(.locals &opt n)\n\nShow local bindings" :value .locals}
    '.fn @{:doc "(.fn &opt n)\n\nGet the current function." :value .fn}
    '.slots @{:doc "(.slots &opt n)\n\nGet an array of slots in a stack frame." :value .slots}
    '.slot @{:doc "(.slot &opt nth frame-idx)\n\nGet the value of the nth slot." :value .slot}
    '.disasm @{:doc "(.disasm &opt n)\n\nGets the assembly for the current function." :value .disasm}
    '.bytecode @{:doc "(.bytecode &opt n)\n\nGet the bytecode for the current function." :value .bytecode}
    '.ppasm @{:doc "(.ppasm &opt n)\n\nPretty prints the assembly for the current function." :value .ppasm}
    '.breakall @{:doc "(.breakall &opt n)\n\nSet breakpoints on all instructions in the current function." :value .breakall}
    '.clearall @{:doc "(.clearall &opt n)\n\nClear all breakpoints on the current function." :value .clearall}
    '.source @{:doc "(.source &opt n)\n\nShow the source code for the function being debugged." :value .source}
    '.break @{:doc "(.break)\n\nSet breakpoint at the current pc." :value .break}
    '.clear @{:doc "(.clear)\n\nClear the current breakpoint." :value .clear}
    '.next @{:doc "(.next &opt n)\n\nGo to the next breakpoint." :value .next}
    '.nextc @{:doc "(.nextc &opt n)\n\nGo to the next breakpoint, clearing the current breakpoint." :value .nextc}
    '.step @{:doc "(.step &opt n)\n\nExecute the next n instructions." :value .step}})
(defn debugger
  [fib &opt level]
  (default level 1)
  (def nextenv (make-env (fiber/getenv fib)))
  (put nextenv :fiber fib)
  (put nextenv :debug-level level)
  (put nextenv :signal (fiber/last-value fib))

  # Read as the debugger starts: a program that can start it, as one that loads a module when it
  # runs, need not hold the commands, whose name would bring them in.
  (merge-into nextenv ((compile (symbol "debugger-env") root-env)))
  (defn debugger-chunks [buf p]
    (def status (:state p :delimiters))
    (def c ((:where p) 0))
    (def prpt (string "debug[" level "]:" c ":" status "> "))
    (getline prpt buf nextenv))
  (eprint "entering debug[" level "] - (quit) to exit")
  (flush)
  (run-context
    {:chunks debugger-chunks
     :on-status (debugger-on-status nextenv (+ 1 level) true)
     :env nextenv})
  (eprint "exiting debug[" level "]")
  (flush)
  (nextenv :resume-value))
(defn debugger-on-status
  [env &opt level is-repl]
  (default level 1)
  (fn :debugger [f x]
    (def fs (fiber/status f))
    (if (= :dead fs)
      (when is-repl
        (put env '_ @{:value x})
        (def pf (get env *pretty-format* "%q"))
        (try
          (printf pf x)
          ([e]
            (eprintf "bad pretty format %v: %v" pf e)
            (eflush)))
        (flush))
      (do
        (debug/stacktrace f x "")
        (eflush)
        (if (get env :debug) (debugger f level))))))
(defn dofile
  [path &named exit env source expander evaluator read parser]
  (def f (case (type path)
           :core/file path
           :core/stream path
           (file/open path :rb)))
  (def path-is-file (= f path))
  (default env ((dyn *module-make-env* make-env)))
  (def spath (string path))
  (put env :source (or source (if-not path-is-file spath path)))
  (var exit-error nil)
  (var exit-fiber nil)
  (defn chunks [buf _] (:read f 4096 buf))
  (defn bp [&opt x y]
    (when exit
      (bad-parse x y)
      (os/exit 1))
    (put env :exit true)
    (def buf @"")
    (with-dyns [*err* buf]
      (bad-parse x y))
    (set exit-error (string/slice buf 0 -2)))
  (defn bc [&opt x y z a b]
    (when exit
      (bad-compile x y z a b)
      (os/exit 1))
    (put env :exit true)
    (def buf @"")
    (with-dyns [*err* buf]
      (bad-compile x nil z a b))
    (set exit-error (string/slice buf 0 -2))
    (set exit-fiber y))
  (unless f
    (error (string "could not find file " path)))
  (janetc/debugged-file! path)
  (def nenv
    (run-context {:env env
                  :chunks chunks
                  :on-parse-error bp
                  :on-compile-error bc
                  :on-status (fn [f x]
                               (when (not= (fiber/status f) :dead)
                                 (when exit
                                   (debug/stacktrace f x "")
                                   (eflush)
                                   (os/exit 1))
                                 (if (get env :debug)
                                   ((debugger-on-status env) f x)
                                   (do
                                     (put env :exit true)
                                     (set exit-error x)
                                     (set exit-fiber f)))))
                  :evaluator evaluator
                  :expander expander
                  :read read
                  :parser parser
                  :source (or source (if path-is-file :<anonymous> spath))}))
  (if-not path-is-file (:close f))
  (when exit-error
    (if exit-fiber
      (propagate exit-error exit-fiber)
      (error exit-error)))
  nenv)
(defn repl
  [&opt chunks onsignal env parser read]
  (default env (make-env))
  (default chunks
    (fn :chunks [buf p]
      (def custom-prompt (get env *repl-prompt*))
      (def repl-prompt
        (if custom-prompt
          (custom-prompt p)
          (string
            "repl:"
            ((:where p) 0)
            ":"
            (:state p :delimiters) "> ")))
      (getline repl-prompt buf env)))
  (run-context {:env env
                :chunks chunks
                :on-status (or onsignal (debugger-on-status env 1 true))
                :parser parser
                :read read
                :source :repl}))

# Runs a part of a program's source, that starts at line and col of the file where, as the program
# itself is run by janet: one form, or all from there on (lib/janetc/lower.sls, form-guard).
# main?: the source is the program's own, not a module's, so an error ends the program.
(defn- run-source [text line col env where main?]
  (def p (parser/new))
  (parser/where p line (- col 1))
  (var chunk text)
  (var exit nil)
  (var failed nil)
  (defn fail [err fib]
    (when main?
      (eflush)
      (os/exit 1))
    (put env :exit true)
    (set failed [err fib]))
  (defn message [report & args]
    (if main?
      (report ;args)
      (do
        (def buf @"")
        (with-dyns [*err* buf] (report ;args))
        (string/slice buf 0 -2))))
  (run-context
    {:env env
     :parser p
     :source where
     :chunks (fn [buf _] (buffer/push buf chunk) (set chunk ""))
     :on-parse-error (fn [p where] (fail (message bad-parse p where) nil))
     :on-compile-error (fn [msg macrof where &opt line col]
                         (fail (message bad-compile msg (if main? macrof) where line col) macrof))
     :on-compile-warning (fn [msg level where &opt line col]
                           (unless (janetc/warned? msg level where line col)
                             (warn-compile msg level where line col)))
     :on-status (fn [f x]
                  (if (= (fiber/status f) :dead)
                    (set exit (env :exit))
                    (do
                      (if main? (debug/stacktrace f x ""))
                      (fail x f))))})
  (when failed
    (def [err fib] failed)
    (if fib (propagate err fib) (error err)))
  # The forms after this one see it.
  (if exit (put env :exit exit)))

# ---- modules (boot.janet) ------------------------------------------------------------
# boot.janet's. module/cache and module/loading are the runtime's, which an import that is
# compiled into the program shares with these functions (lib/janet/runtime.sls).
(defn- check-dyn-relative [x] (if (string/has-prefix? "@" x) x))
(defn- check-relative [x] (if (string/has-prefix? "." x) x))
(defn- check-preloadable [x] (if-not (or (string/has-prefix? "/" x) (string/find "." x) (string/find "@" x)) x))
(defn- check-is-dep [x] (unless (or (string/has-prefix? "/" x) (string/has-prefix? "@" x) (string/has-prefix? "." x)) x))
(defn- check-project-relative [x] (if (string/has-prefix? "/" x) x))
(defn- module-add-paths-to [mp ext loader]
  (defn- find-prefix
    [pre]
    (or (find-index |(and (string? ($ 0)) (string/has-prefix? pre ($ 0))) mp) 0))
  (def dyn-index (find-prefix ":@all:"))
  (array/insert mp dyn-index [(string ":@all:" ext) loader check-dyn-relative])
  (def all-index (find-prefix ".:all:"))
  (array/insert mp all-index [(string ".:all:" ext) loader check-project-relative])
  (def sys-index (find-prefix ":sys:"))
  (array/insert mp sys-index [(string ":sys:/:all:" ext) loader check-is-dep])
  (def curall-index (find-prefix ":cur:/:all:"))
  (array/insert mp curall-index [(string ":cur:/:all:" ext) loader check-relative])
  mp)
(defn- module-add-file-extension-to [mp ext loader]
  (assert (string/has-prefix? "." ext) "file extension must have . prefix")
  (array/insert mp 0 [":all:" loader (fn :check-ext [x] (string/has-suffix? ext x))])
  mp)
(defn- module-add-syspath-to [mp path]
  (def copies @[])
  (var last-index 0)
  (eachp [index entry] mp
    (def pattern (first entry))
    (when (and (string? pattern) (string/has-prefix? ":sys:/" pattern))
      (set last-index index)
      (array/push copies [(string/replace ":sys:" path pattern) ;(drop 1 entry)])))
  (array/insert mp (+ 1 last-index) ;copies)
  mp)
# The prelude splices definitions only, so boot.janet's top-level setup calls run here, and
# cli-main's of module/add-syspath.
(def module/paths
  (do
    (def mp @[])
    (module-add-paths-to mp ":native:" :native)
    (module-add-paths-to mp "/init.janet" :source)
    (module-add-paths-to mp ".janet" :source)
    (module-add-paths-to mp ".jimage" :image)
    (module-add-file-extension-to mp ".janet" :source)
    (module-add-file-extension-to mp ".jimage" :source)
    (module-add-file-extension-to mp ".so" :native)
    (module-add-file-extension-to mp ".dll" :native)
    (array/insert mp 0
                  [(fn is-cached [path] (if (in (dyn *module-cache* module/cache) path) path))
                   :preload
                   check-preloadable])
    (each path (reverse (janetc/more-syspaths)) (module-add-syspath-to mp path))
    mp))
(defn module/add-paths [ext loader]
  (module-add-paths-to (dyn *module-paths* module/paths) ext loader))
(defn module/add-file-extension [ext loader]
  (module-add-file-extension-to (dyn *module-paths* module/paths) ext loader))
(defn module/add-syspath [path]
  (module-add-syspath-to (dyn *module-paths* module/paths) path))
(defn- mod-filter
  [x path]
  (case (type x)
    :nil path
    :string (string/has-suffix? x path)
    (x path)))
(defn module/find
  [path &opt find-all]
  (var ret nil)
  (def mp (dyn *module-paths* module/paths))
  (def all-matches (if find-all @[]))
  (each [p mod-kind checker] mp
    (when (mod-filter checker path)
      (if (function? p)
        (when-let [res (p path)]
          (set ret [res mod-kind])
          (if find-all (array/push all-matches ret) (break)))
        (do
          (def fullpath (string (module/expand-path path p)))
          # A module compiled into the program stands for its file.
          (when (or (fexists fullpath) (janetc/compiled-module? fullpath))
            (set ret [fullpath mod-kind])
            (if find-all (array/push all-matches ret) (break)))))))
  (if find-all (break all-matches))
  (if ret ret
    (let [expander (fn :expander [[t _ chk]]
                     (when (string? t)
                       (when (mod-filter chk path)
                         (module/expand-path path t))))
          paths (filter identity (map expander mp))
          str-parts (interpose "\n    " paths)]
      [nil (string "could not find module " path ":\n    " ;str-parts)])))
(def module/loaders
  @{:native (fn native-loader [path &] (native path ((dyn *module-make-env* make-env))))
    :source (fn source-loader [path args]
              (if (janetc/loads-compiled? path args) (break (janetc/load-compiled path args)))
              (def ml (dyn *module-loading* module/loading))
              (put ml path true)
              (defer (put ml path nil)
                (dofile path ;args)))
    :preload (fn preload-loader [path & args]
               (def mc (dyn *module-cache* module/cache))
               (when-let [m (in mc path)]
                 (if (function? m)
                   (set (mc path) (m path ;args))
                   m)))
    :image (fn image-loader [path &] (load-image (slurp path)))})
(defn- require-1
  [path args kargs]
  (def [fullpath mod-kind]
    (if-let [loader (get kargs :loader)]
      [path loader]
      (module/find path)))
  (unless fullpath (error mod-kind))
  (def mc (dyn *module-cache* module/cache))
  (def ml (dyn *module-loading* module/loading))
  (def mls (dyn *module-loaders* module/loaders))
  (if-let [check (if-not (get kargs :fresh) (in mc fullpath))]
    check
    (if (get ml fullpath)
      (error (string "circular dependency " fullpath " detected"))
      (do
        (def loader (if (keyword? mod-kind) (get mls mod-kind) mod-kind))
        (unless loader (error (string "module type " mod-kind " unknown")))
        (def env (loader fullpath args))
        (put mc fullpath env)
        env))))
(defn require
  [path & args]
  (require-1 path args (struct ;args)))
(defn import*
  [path & args]
  (def env (curenv))
  (def kargs (table ;args))
  (def {:as as
        :prefix prefix
        :export ep
        :only only} kargs)
  (def newenv (require-1 path args kargs))
  (def prefix (or
                (and as (string as "/"))
                prefix
                (string (first (string/split "." (last (string/split "/" path)))) "/")))
  (merge-module env newenv prefix ep only))
(defn- no-side-effects [src]
  (cond
    (tuple? src)
    (if (= (tuple/type src) :brackets)
      (all no-side-effects src))
    (array? src)
    (all no-side-effects src)
    (dictionary? src)
    (and (all no-side-effects (keys src))
         (all no-side-effects (values src)))
    true))
# The :flycheck metadata boot.janet puts in the entries of core names (root-env's have none here),
# and its flycheck-specials.
(defn- core-flycheck [name evaluator]
  (defn safe-def [thunk source env where]
    (if-let [ve (get env (source 1))
             fc (get ve :flycheck)]
      (cond
        (function? fc)
        (fc thunk source env where)
        fc
        (thunk))
      (if (no-side-effects (last source))
        (thunk))))
  (defn importer [thunk source env where]
    (let [[l c] (tuple/sourcemap source)
          newtup (tuple/setmap (tuple ;source :evaluator evaluator) l c)]
      ((compile newtup env where))))
  (defn use-modules [thunk source env where]
    (each a (drop 1 source) (import* (string a) :prefix "" :evaluator evaluator)))
  (get {'defn true 'defn- true 'defmacro true 'defmacro- true 'assert true 'defdyn true 'varfn true
        'ffi/defbind true 'ffi/defbind-alias true
        'def safe-def 'var safe-def 'def- safe-def 'var- safe-def 'defglobal safe-def 'varglobal safe-def
        'import importer 'import* importer 'dofile importer 'require importer
        'use use-modules} name))
(defn- flycheck-evaluator [thunk source env where]
  (when (and (tuple? source) (= (tuple/type source) :parens))
    (def head (source 0))
    (def entry (get env head))
    (def fc (if (or (nil? entry) (= head 'def) (= head 'var))
              (core-flycheck head flycheck-evaluator)
              (get entry :flycheck)))
    (cond
      (function? fc)
      (fc thunk source env where)
      fc
      (thunk))))
(defn flycheck [path &keys kwargs]
  (def new-env (make-env (get kwargs :env)))
  (put new-env *flychecking* true)
  (put new-env *module-cache* @{})
  (put new-env *module-loading* @{})
  (put new-env *module-make-env* (fn :make-flycheck-env [&] (make-env new-env)))
  (try
    (dofile path :evaluator flycheck-evaluator ;(kvs kwargs) :env new-env)
    ([e f]
      (debug/stacktrace f e "")))
  nil)

# ---- runtime macro expansion ---------------------------------------------------------
# janetc compiles most of boot.janet's macros itself, or from the definitions above, which
# expand to code it lowers well. The definitions below are boot.janet's own, as functions:
# they are what (dyn 'when) and a macro's name used as a value give in a running program, so
# macex1, macex and a direct call of the macro's function return Janet's expansion. They are
# linked only into programs that mention macex1 or macex, and otherwise read by runtime eval
# when needed (lower.sls, jboot-macros!). Templates that name a macro by symbol in boot.janet
# (if-let, defer) build the symbol, so they do not pull in the prelude's macro of that name.
(defn- macex-assert [x &opt err]
  (def v (gensym))
  ~(do
     (def ,v ,x)
     (if ,v
       ,v
       (,error ,(if err err (string/format "assert failure in %j" x))))))
(defn- macex-defdyn [alias & more]
  (if-not (symbol? alias) (error "alias must be a symbol"))
  (if-not (> (length alias) 2) (error "name must have leading and trailing '*' characters"))
  (if-not (= 42 (get alias 0) (get alias (- (length alias) 1))) (error "name must have leading and trailing '*' characters"))
  (def kw (keyword (dyn :defdyn-prefix) (string/slice alias 1 -2)))
  ~(def ,alias :dyn ,;more ,kw))
(defn- macex-cond [& clauses]
  (defn aux [i]
    (def restlen (- (length clauses) i))
    (if (= restlen 0) nil
      (if (= restlen 1) (in clauses i)
        (tuple 'if (in clauses i) (in clauses (+ i 1)) (aux (+ i 2))))))
  (aux 0))
(defn- macex-case [dispatch & clauses]
  (def atm (idempotent? dispatch))
  (def sym (if atm dispatch (gensym)))
  (defn aux [i]
    (def restlen (- (length clauses) i))
    (if (= restlen 0) nil
      (if (= restlen 1) (in clauses i)
        (tuple 'if (tuple = sym (in clauses i))
               (in clauses (+ i 1))
               (aux (+ i 2))))))
  (if atm
    (aux 0)
    (tuple 'do
           (tuple 'def sym dispatch)
           (aux 0))))
(defn- macex-let [bindings & body]
  (if (odd? (length bindings)) (error "expected even number of bindings to let"))
  (def len (length bindings))
  (var i 0)
  (var accum @['do])
  (while (< i len)
    (array/push accum (tuple 'def (get bindings i) (get bindings (+ i 1))))
    (+= i 2))
  (array/concat accum body)
  (tuple/slice accum 0))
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
(defn- macex-try [body catch]
  (assert (and (not (empty? catch)) (indexed? (catch 0))) "the first element of `catch` must be a tuple or array")
  (let [[err fib] (catch 0)
        r (gensym)
        f (gensym)]
    ~(let [,f (,fiber/new (fn :try [] ,body) :ie)
           ,r (,resume ,f)]
       (if (,= (,fiber/status ,f) :error)
         (do
           ,(if err ~(def ,err ,r))
           ,(if fib ~(def ,fib ,f))
           ,;(tuple/slice catch 1))
         ,r))))
(defn- macex-with-syms [syms & body]
  (def accum @[])
  (for i 0 (length syms) (array/push accum (in syms i) [gensym]))
  ~(let (,;accum) ,;body))
(defn- macex-chr [c]
  (unless (and (string? c) (= (length c) 1))
    (error (string/format "expected string of length 1, got %v" c)))
  (c 0))
(defn- macex-if-let [bindings tru &opt fal]
  (def len (length bindings))
  (if (= 0 len) (error "expected at least 1 binding"))
  (if (odd? len) (error "expected an even number of bindings"))
  (def fal2 (macex fal))
  (defn aux [i]
    (if (>= i len)
      tru
      (do
        (def bl (in bindings i))
        (def br (in bindings (+ 1 i)))
        (if (symbol? bl)
          ~(if (def ,bl ,br) ,(aux (+ 2 i)) ,fal2)
          (let [sym (gensym)]
            ~(if (def ,sym ,br)
               (do (def ,bl ,sym) ,(aux (+ 2 i)))
               ,fal2))))))
  (aux 0))
(defn- macex-for-var-template [i start stop step comparison delta body]
  (def s (gensym))
  (def st (if (idempotent? step) step (gensym)))
  (def loop-body
    ~(while (,comparison ,i ,s)
       ,;body
       (set ,i (,delta ,i ,st))))
  ~(do
     (var ,i ,start)
     (def ,s ,stop)
     ,;(if (= st step) [] [~(def ,st ,step)])
     ,(if (and (number? st) (> st 0))
        loop-body
        ~(if (,> ,st 0) ,loop-body))))
(defn- macex-for-template [binding start stop step comparison delta body]
  (def i (gensym))
  (macex-for-var-template i start stop step comparison delta
                          [~(def ,binding ,i) ;body]))
(defn- macex-range-template [binding object kind rest op comparison]
  (if (not (indexed? object)) (error (string "expected tuple for range, got " object)))
  (def [a b c] object)
  (def [start stop step]
    (case (length object)
      1 (case kind :range [0 a 1] :down [a 0 1])
      2 [a b 1]
      [a b c]))
  (macex-for-template binding start stop step comparison op [rest]))
(defn- macex-each-template [binding inx kind body]
  (def k (gensym))
  (def ds (if (idempotent? inx) inx (gensym)))
  ~(do
     ,(unless (= ds inx) ~(def ,ds ,inx))
     (var ,k (,next ,ds nil))
     (while (,not= nil ,k)
       (def ,binding
         ,(case kind
            :each ~(,in ,ds ,k)
            :keys k
            :pairs ~[,k (,in ,ds ,k)]))
       ,;body
       (set ,k (,next ,ds ,k)))))
# boot is the table of ports below: boot.janet writes (as-macro ,let ...), with the macro
# itself, where janetc's own templates name it.
(defn- macex-loop1 [boot body head i]
  (if (<= (length head) i)
    ~(do ,;body)
    (do
      (def binding (get head i))
      (def verb (in head (+ i 1)))
      (if (keyword? binding)
        (let [rest (macex-loop1 boot body head (+ i 2))]
          (case binding
            :until ~(do (if ,verb (break) nil) ,rest)
            :while ~(do (if ,verb nil (break)) ,rest)
            :let ~(as-macro ,(boot 'let) ,verb (do ,rest))
            :after ~(do ,rest ,verb nil)
            :before ~(do ,verb ,rest nil)
            :repeat (let [iter (gensym)]
                      ~(do (var ,iter ,verb) (while (,> ,iter 0) ,rest (as-macro ,(boot '--) ,iter))))
            :when ~(as-macro ,(boot 'when) ,verb ,rest)
            :unless ~(as-macro ,(boot 'unless) ,verb ,rest)
            (error (string "unexpected loop modifier " binding))))
        (let [object (in head (+ i 2))
              rest (macex-loop1 boot body head (+ i 3))]
          (case verb
            :range (macex-range-template binding object :range rest + <)
            :range-to (macex-range-template binding object :range rest + <=)
            :down (macex-range-template binding object :down rest - >)
            :down-to (macex-range-template binding object :down rest - >=)
            :keys (macex-each-template binding object :keys [rest])
            :pairs (macex-each-template binding object :pairs [rest])
            :in (macex-each-template binding object :each [rest])
            :iterate (let [it (gensym)]
                       ~(do (var ,it nil) (while (set ,it ,object) (def ,binding ,it) ,rest)))
            (error (string "unexpected loop verb " verb))))))))
(defn- macex-check-body [body]
  (if (= (length body) 0) (maclintf :normal "empty loop body")))
(defn- macex-juxt [& funs]
  (def parts @['tuple])
  (def $args (gensym))
  (each f funs
    (array/push parts (tuple apply f $args)))
  (tuple 'fn :juxt (tuple '& $args) (tuple/slice parts 0)))
(defn- macex-thread [last?]
  (fn [x & forms]
    (defn fop [prev n]
      (def [h t] (if (= :tuple (type n)) [(in n 0) (array/slice n 1)] [n @[]]))
      (keep-syntax! n (if last? (array/concat @[h] t @[prev]) (array/concat @[h prev] t))))
    (reduce fop x forms)))
(defn- macex-short-thread [boot last?]
  (fn [x & forms]
    (defn fop [prev n]
      (def [h t] (if (= :tuple (type n)) [(in n 0) (array/slice n 1)] [n @[]]))
      (def sym (gensym))
      (def parts (if last? (array/concat @[h] t @[sym]) (array/concat @[h sym] t)))
      ~(as-macro ,(boot 'let) [,sym ,prev] (if ,sym ,(keep-syntax! n parts))))
    (reduce fop x forms)))
(defn- macex-as [binder]
  (fn [x as & forms]
    (var prev x)
    (each form forms
      (def sym (gensym))
      (def next-prev (postwalk (fn [y] (if (= y as) sym y)) form))
      (set prev ~(,binder [,sym ,prev] ,next-prev)))
    prev))
(defn- macex-match [x & cases]
  # Partition body into sections.
  (def oddlen (odd? (length cases)))
  (def else (if oddlen (last cases)))
  (def patterns (partition 2 (if oddlen (tuple/slice cases 0 -2) cases)))
  # Keep an array for accumulating the compilation output
  (def x-sym (if (idempotent? x) x (gensym)))
  (def accum @[])
  (if (not= x x-sym) (array/push accum ['def x-sym x]))
  # Table of gensyms
  (def symbols @{[nil nil] x-sym})
  (def length-symbols @{})
  (defn emit [x] (array/push accum x))
  (defn emit-branch [condition result] (array/push accum :branch condition result))
  (defn get-sym [parent-sym key]
    (def symbol-key [parent-sym key])
    (or (get symbols symbol-key)
        (let [s (gensym)]
          (put symbols symbol-key s)
          (emit ['def s [get parent-sym key]])
          s)))
  (defn get-length-sym [parent-sym]
    (or (get length-symbols parent-sym)
        (let [s (gensym)]
          (put length-symbols parent-sym s)
          (emit ['def s ['if [indexed? parent-sym] [length parent-sym]]])
          s)))
  (defn arr? [pattern]
    (def t (type pattern))
    (or (= t :array) (and (= t :tuple) (= (tuple/type pattern) :brackets))))
  (defn visit-pattern-1 [b2g parent-sym key pattern]
    (if (= pattern '_) (break))
    (def s (get-sym parent-sym key))
    (def t (type pattern))
    (cond
      # match local binding
      (= t :symbol)
      (let [x (in b2g pattern)]
        (if x (array/push x s) (put b2g pattern @[s])))
      # match quoted literal
      (and (= t :tuple) (= 2 (length pattern)) (= 'quote (pattern 0)))
      (break)
      # match data structure template
      (or (= t :struct) (= t :table))
      (eachp [i sub-pattern] pattern
        (visit-pattern-1 b2g s i sub-pattern))
      (arr? pattern)
      (do
        (get-length-sym s)
        (eachp [i sub-pattern] pattern
          (when (= sub-pattern '&)
            (when (<= (length pattern) (+ i 1))
              (error "expected symbol following & in pattern"))
            (when (< (+ i 2) (length pattern))
              (error (string/format "expected a single symbol follow '& in pattern, found %q" (slice pattern (+ i 1)))))
            (when (not= (type (pattern (+ i 1))) :symbol)
              (error (string/format "expected symbol following & in pattern, found %q" (pattern (+ i 1)))))
            (put b2g (pattern (+ i 1)) @[[slice s i]])
            (break))
          (when (= sub-pattern '$)
            (when (not= (length pattern) (+ i 1))
              (error "expected $ to be last symbol in pattern"))
            (break))
          (visit-pattern-1 b2g s i sub-pattern)))
      # match global unification
      (and (= t :tuple) (= 2 (length pattern)) (= '@ (pattern 0)))
      (break)
      # match predicated binding
      (and (= t :tuple) (>= (length pattern) 2))
      (visit-pattern-1 b2g parent-sym key (pattern 0))))
  (defn visit-pattern-2 [anda gun preds parent-sym key pattern]
    (if (= pattern '_) (break))
    (def s (get-sym parent-sym key))
    (def t (type pattern))
    (def isarr (arr? pattern))
    (when isarr
      (array/push anda (get-length-sym s))
      (def amp-index (find-index (fn [x] (= x '&)) pattern))
      (def dollar-index (find-index (fn [x] (= x '$)) pattern))
      (def pattern-len (or dollar-index amp-index (length pattern)))
      (array/push anda [(if dollar-index = <=) pattern-len (get-length-sym s)]))
    (cond
      # match data structure template
      (or (= t :struct) (= t :table))
      (eachp [i sub-pattern] pattern
        (array/push anda [not= nil (get-sym s i)])
        (visit-pattern-2 anda gun preds s i sub-pattern))
      isarr
      (eachp [i sub-pattern] pattern
        # stop recursing to sub-patterns if the rest sigil is found
        (when (or (= sub-pattern '$) (= sub-pattern '&))
          (break))
        (visit-pattern-2 anda gun preds s i sub-pattern))
      # match local binding
      (= t :symbol) (break)
      # match quoted literal
      (and (= t :tuple) (= 2 (length pattern)) (= 'quote (pattern 0)))
      (array/push anda ['= s pattern])
      # match global unification
      (and (= t :tuple) (= 2 (length pattern)) (= '@ (pattern 0)))
      (let [x (in gun (pattern 1))]
        (if x (array/push x s) (put gun (pattern 1) @[s])))
      # match predicated binding
      (and (= t :tuple) (>= (length pattern) 2))
      (do
        (array/push preds ;(tuple/slice pattern 1))
        (visit-pattern-2 anda gun preds parent-sym key (pattern 0)))
      # match literal
      (array/push anda ['= s pattern])))
  # Compile the patterns
  (each [pattern expression] patterns
    (def b2g @{})
    (def gun @{})
    (def preds @[])
    (visit-pattern-1 b2g nil nil pattern)
    (def anda @['and])
    (visit-pattern-2 anda gun preds nil nil pattern)
    # Local unification
    (def unify @[])
    (each syms b2g
      (when (< 1 (length syms))
        (array/push unify [= ;syms])))
    # Global unification
    (eachp [binding syms] gun
      (array/push unify [= binding ;syms]))
    (sort unify)
    (array/concat anda unify)
    # Final binding
    (def defs (seq [[k v] :in (sort (pairs b2g))] ['def k (first v)]))
    (def unused-defs (seq [[k v] :in (sort (pairs b2g))] ['def k :unused (first v)]))
    # Predicates
    (unless (empty? preds)
      (array/push anda ~(do ,;unused-defs (and ,;preds))))
    (emit-branch (tuple/slice anda) ['do ;(if (next preds) unused-defs defs) expression]))
  # Expand branches
  (def stack @[else])
  (each el (reverse accum)
    (if (= :branch el)
      (let [condition (array/pop stack)
            truthy (array/pop stack)
            if-form ~(if ,condition ,truthy
                       ,(case (length stack)
                          0 nil
                          1 (stack 0)
                          ~(do ,;(reverse stack))))]
        (array/remove stack 0 (length stack))
        (array/push stack if-form))
      (array/push stack el)))
  ~(do ,;(reverse stack)))
(defn- macex-short-fn [arg &opt name]
  (var max-param-seen -1)
  (var vararg false)
  (defn saw-special-arg [num] (if (> num max-param-seen) (set max-param-seen num)))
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
              (unless (nat? num) (error (string/format "expected indexed parameter, got %s" x)))
              (unless (<= num 9999) (error (string/format "too many short-fn parameters (%s)" x)))
              (saw-special-arg num)
              (symbol prefix x))
            x)))
      x))
  (def expanded (macex arg on-binding))
  (def name-splice (if name [name] [:short-fn]))
  (def fn-args (seq [i :range [0 (+ 1 max-param-seen)]] (symbol prefix '$ i)))
  ~(fn ,;name-splice [,;fn-args ,;(if vararg ['& (symbol prefix '$&)] [])] ,expanded))
(defn- macex-import [path & args]
  (unless (even? (length args)) (error (string/format "args should have even length: %n" args)))
  (def argm @[])
  (forv i 0 (/ (length args) 2)
    (def k (args (* 2 i)))
    (def v (args (+ 1 (* 2 i))))
    (unless (keyword? k) (error (string/format "expected keyword, got %s: %n" (type k) k)))
    (array/push argm k (case k :as (string v) :only ~(quote ,v) v)))
  (tuple import* (string path) ;argm))
(defn- macex-acquire-release [acq rel lock body]
  (def l (gensym))
  ~(do
     (def ,l ,lock)
     (,acq ,l)
     (,(symbol "defer") (,rel ,l)
       ,;body)))
(defn- macex-delay [& forms]
  (def state (gensym))
  (def loaded (gensym))
  ~((fn :delay []
      (var ,state nil)
      (var ,loaded nil)
      (fn []
        (if ,loaded
          ,state
          (do
            (set ,loaded true)
            (set ,state (do ,;forms))))))))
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
    (def entry (or (janetc/macro-entry h) {}))
    (def m (do (def r (get entry :ref)) (if r (in r 0) (get entry :value))))
    (def m? (in entry :macro))
    (cond
      s (keep-syntax t (s t))
      m? (do (setdyn :macro-form t) (%%tail (m ;(tuple/slice t 1))))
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

# boot.janet module/value.
(defn module/value
  [module sym &opt private]
  (def entry (get module sym))
  (if entry
    (let [v (in entry :value)
          r (in entry :ref)
          p (in entry :private)]
      (if p (if private nil (break)))
      (if (and r (array? r))
        (get r 0)
        v))))

# boot.janet bundle tools. Bundle scripts and installed modules are loaded at run time by
# `require`, which runs their source through runtime eval.
(def- seps {:windows "\\" :mingw "\\" :cygwin "\\"})
(defn- sep [] (get seps (os/which) "/"))

(defn- bundle-dir
  [&opt bundle-name]
  (def s (sep))
  (string (os/realpath (dyn *syspath*)) s "bundle" (if bundle-name s) bundle-name))

(defn- bundle-file
  [bundle-name filename]
  (def s (sep))
  (string (os/realpath (dyn *syspath*)) s "bundle" s bundle-name s filename))

(defn- get-manifest-filename
  [bundle-name]
  (bundle-file bundle-name "manifest.jdn"))

(defn- prime-bundle-paths
  []
  (def s (sep))
  (def path (bundle-dir))
  (os/mkdir path)
  (assertf (os/stat path :mode) "%v" path))

(defn- get-files [manifest]
  (def files (get manifest :files @[]))
  (put manifest :files files)
  files)

(defn- rmrf
  "rm -rf in janet"
  [x]
  (case (os/lstat x :mode)
    nil nil
    :directory (do
                 (def s (sep))
                 (each y (os/dir x)
                   (rmrf (string x s y)))
                 (os/rmdir x))
    (os/rm x))
  nil)

(defn- copyfile
  [from to]
  (if-with [ffrom (file/open from :rb)]
    (if-with [fto (file/open to :wb)]
      (do
        (def perm (os/stat from :permissions))
        (def b (buffer/new 0x10000))
        (forever
          (file/read ffrom 0x10000 b)
          (when (empty? b) (buffer/trim b) (os/chmod to perm) (break))
          (file/write fto b)
          (buffer/clear b)))
      (errorf "destination file %s cannot be opened for writing" to))
    (errorf "source file %s cannot be opened for reading" from)))

(defn- copyrf
  [from to]
  (case (os/stat from :mode)
    :file (copyfile from to)
    :directory (do
                 (def s (sep))
                 (os/mkdir to)
                 (each y (os/dir from)
                   (copyrf (string from s y) (string to s y)))))
  nil)

(defn- sync-manifest
  [manifest]
  (def bn (get manifest :name))
  (def manifest-name (get-manifest-filename bn))
  (def b @"")
  (buffer/format b "%j" manifest) # make sure it is valid jdn
  (buffer/clear b)
  (buffer/format b "%.99m\n" manifest)
  (spit manifest-name b))

(defn bundle/manifest
  "Get the manifest for a given installed bundle."
  [bundle-name]
  (def name (get-manifest-filename bundle-name))
  (assertf (fexists name) "no bundle %v found" bundle-name)
  (parse (slurp name)))

(defn- get-bundle-module
  [bundle-name]
  (def manifest (bundle/manifest bundle-name))
  (def dir (os/cwd))
  (def workdir (get manifest :local-source "."))
  (def fixed-syspath (os/realpath (dyn *syspath*)))
  (try
    (os/cd workdir)
    ([_] (print "cannot enter source directory " workdir " for bundle " bundle-name)))
  (defer (os/cd dir)
    (def new-env (make-env))
    (put new-env *module-cache* @{})
    (put new-env *module-loading* @{})
    (put new-env *module-make-env* (fn make-bundle-env [&] (make-env new-env)))
    (put new-env :workdir workdir)
    (put new-env :name bundle-name)
    (put new-env *syspath* fixed-syspath)
    (with-env new-env
      (put new-env :bundle-dir (bundle-dir bundle-name)) # get the syspath right
      (try
        (require (string "@syspath/bundle/" bundle-name))
        ([e f]
          (def pfx "could not find module @syspath/bundle/")
          (def msg (if (and (string? e)
                            (string/has-prefix? pfx e))
                     "bundle must contain bundle.janet or bundle/init.janet"
                     e))
          (propagate msg f))))))

(defn- do-hook
  [module bundle-name hook & args]
  (def hookf (module/value module (symbol hook)))
  (unless hookf (break))
  (def dir (os/cwd))
  (os/cd (get module :workdir "."))
  (defer (os/cd dir)
    (print "running hook " hook " for bundle " bundle-name)
    (hookf ;args)))

(defn bundle/list
  "Get a list of all installed bundles in lexical order."
  []
  (def d (bundle-dir))
  (if (os/stat d :mode)
    (sort (os/dir d))
    @[]))

(defn- bundle-uninstall-unchecked
  [bundle-name]
  (def man (bundle/manifest bundle-name))
  (def all-hooks (get man :hooks @[]))
  (when (index-of :uninstall all-hooks)
    (def module (get-bundle-module bundle-name))
    (do-hook module bundle-name :uninstall man))
  (def files (get man :files []))
  (each file (reverse files)
    (print "remove " file)
    (case (os/stat file :mode)
      :file (os/rm file)
      :directory (try (os/rmdir file) ([e] (print "  referenced by other bundles, " e))))) # directory may not be empty
  (rmrf (bundle-dir bundle-name))
  nil)

(defn bundle/uninstall
  ``Remove a bundle from the current syspath. There is 1 hook called during
  uninstallation (uninstall). A user can register a hook by defining a
  function with the same name in the bundle script.``
  [bundle-name]
  (def breakage @{})
  (each b (bundle/list)
    (unless (= b bundle-name)
      (def m (bundle/manifest b))
      (def deps (get m :dependencies []))
      (each d deps
        (if (= d bundle-name) (put breakage b true)))))
  (when (next breakage)
    (def breakage-list (sorted (keys breakage)))
    (errorf "cannot uninstall %s, breaks dependent bundles %n" bundle-name breakage-list))
  (bundle-uninstall-unchecked bundle-name))

(defn bundle/topolist
  "Get topological order of all bundles, such that each bundle is listed after its dependencies."
  []
  (def visited @{})
  (def cycle-detect @{})
  (def order @[])
  (def stack @[])
  (defn visit
    [b]
    (array/push stack b)
    (if (get visited b) (break))
    (if (get cycle-detect b) (errorf "cycle detected in bundle dependencies: %s" (string/join stack " -> ")))
    (put cycle-detect b true)
    (each d (get (bundle/manifest b) :dependencies []) (visit d))
    (put cycle-detect b nil)
    (put visited b true)
    (array/pop stack)
    (array/push order b))
  (each b (bundle/list) (visit b))
  order)

(defn bundle/prune
  ``Remove all orphaned bundles from the current syspath. An orphaned bundle is a
  bundle that is marked for :auto-remove and is not depended on by any other bundle.``
  []
  (def topo (bundle/topolist))
  (def rtopo (reverse topo))
  # Check which auto-remove packages can be dropped
  # Iterate in (reverse) topological order, and if we see an auto-remove package and have not already seen
  # something that depends on it, then it is a root package and can be pruned.
  (def exempt @{})
  (def to-drop @[])
  (each b rtopo
    (def m (bundle/manifest b))
    (if (or (get exempt b) (not (get m :auto-remove)))
      (do
        (put exempt b true)
        (each d (get m :dependencies []) (put exempt d true)))
      (array/push to-drop b)))
  (print "pruning " (length to-drop) " bundles")
  (each b to-drop
    (print "uninstall " b))
  (each b to-drop
    (print "uninstalling " b)
    (bundle-uninstall-unchecked b)))

(defn bundle/installed?
  "Check if a bundle is installed."
  [bundle-name]
  (not (not (os/stat (bundle-dir bundle-name) :mode))))

(defn bundle/install
  ``Install a bundle from the local filesystem. The name of the bundle is
  the value mapped to :name in either `config` or the info file. There are
  5 hooks called during installation (postdeps, clean, build, install and
  check). A user can register a hook by defining a function with the same name
  in the bundle script.``
  [path &keys config]
  (def path (os/realpath path))
  (def s (sep))
  # Detect bundle name
  (def infofile-src1 (string path s "bundle" s "info.jdn"))
  (def infofile-src2 (string path s "info.jdn"))
  (def infofile-src (cond
                      (fexists infofile-src1) infofile-src1
                      (fexists infofile-src2) infofile-src2))
  (def info (-?> infofile-src slurp parse))
  (def bundle-name (get config :name (get info :name)))
  (assertf bundle-name
           "unable to infer bundle name for %v, use :name argument or add :name to info file" path)
  (assertf (not (string/check-set "\\/" bundle-name))
           "bundle name %v cannot contain path separators" bundle-name)
  (assertf (next bundle-name) "cannot use empty bundle-name")
  (assertf (not (fexists (get-manifest-filename bundle-name)))
           "bundle %v is already installed" bundle-name)
  # Check bscript
  (def bscript-src1 (string path s "bundle" s "init.janet"))
  (def bscript-src2 (string path s "bundle.janet"))
  (def bscript-src (cond
                     (fexists bscript-src1) bscript-src1
                     (fexists bscript-src2) bscript-src2))
  # Setup installed paths
  (prime-bundle-paths)
  (os/mkdir (bundle-dir bundle-name))
  # Copy aliased infofile
  (when (fexists infofile-src2)
    (copyfile infofile-src2 (bundle-file bundle-name "info.jdn")))
  # Copy aliased bscript
  (when (fexists bscript-src2)
    (copyfile bscript-src2 (bundle-file bundle-name "init.janet")))
  # Copy some files into the new location unconditionally
  (def implicit-sources (string path s "bundle"))
  (when (= :directory (os/stat implicit-sources :mode))
    (copyrf implicit-sources (bundle-dir bundle-name)))
  (def man @{:name bundle-name :local-source path :files @[]})
  (merge-into man config)
  (sync-manifest man)
  (edefer (do (print "installation error, uninstalling") (bundle/uninstall bundle-name))
    (when info
      (def deps (seq [d :in (get info :dependencies @[])]
                  (string (if (dictionary? d) (get d :name) d))))
      (def missing (filter (complement bundle/installed?) deps))
      (when (next missing)
        (error (string "missing dependencies " (string/join missing ", "))))
      (put man :dependencies deps)
      (put man :info info))
    (def module (get-bundle-module bundle-name))
    (def clean (get config :clean))
    (def check (get config :check))
    (def all-hooks (seq [[k v] :pairs module :when (symbol? k) :unless (get v :private)] (keyword k)))
    (put man :hooks all-hooks)
    (do-hook module bundle-name :dependencies man) # deprecated, use :postdeps
    (do-hook module bundle-name :postdeps man)
    (when clean
      (do-hook module bundle-name :clean man))
    (do-hook module bundle-name :build man)
    (do-hook module bundle-name :install man)
    (if (empty? (get man :files)) (print "no files installed, is this a valid bundle?"))
    (sync-manifest man)
    (when check
      (do-hook module bundle-name :check man)))
  (print "installed " bundle-name)
  (when (or (get man :has-exe)
            # remove eventually
            (get man :has-bin-script))
    (def binpath (string (dyn *syspath*) s "bin"))
    (eprintf "executable files have been installed to %s" binpath))
  (when (get man :has-man)
    (def manpath (string (dyn *syspath*) s "man"))
    (eprintf "man pages have been installed to %s" manpath))
  bundle-name)

(defn- bundle/pack
  ``Take an installed bundle and create a bundle source directory that can be
  used to reinstall the bundle on a compatible system. This is used to create
  backups for installed bundles without rebuilding, or make a prebuilt bundle
  for other systems.``
  [bundle-name dest-dir &opt is-backup]
  (var i 0)
  (def man (bundle/manifest bundle-name))
  (def files (get man :files @[]))
  (assertf (os/mkdir dest-dir) "could not create directory %v (or it already exists)" dest-dir)
  (def s (sep))
  (os/mkdir (string dest-dir s "bundle"))
  (def install-hook (string dest-dir s "bundle" s "init.janet"))
  (edefer (rmrf dest-dir) # don't leave garbage on failure
    (def install-source @[])
    (def syspath (os/realpath (dyn *syspath*)))
    (when is-backup (copyrf (bundle-dir bundle-name) (string dest-dir s "old-bundle")))
    (each file files
      (def {:mode mode :permissions perm} (os/stat file))
      (def relpath (string/triml (slice file (length syspath) -1) s))
      (case mode
        :directory (array/push install-source ~(bundle/add-directory manifest ,relpath ,perm))
        :file (do
                (def filename (string/format "file_%06d" (++ i)))
                (copyfile file (string dest-dir s filename))
                (array/push install-source ~(bundle/add-file manifest ,filename ,relpath ,perm)))
        (errorf "unexpected file %v" file)))
    (def b @"(defn install [manifest]")
    (each form install-source (buffer/format b "\n  %j" form))
    (buffer/push b ")\n")
    (spit install-hook b))
  dest-dir)

(defn bundle/replace
  ``Reinstall an existing bundle from a new directory. Similar to
  bundle/reinstall, but installs the replacement bundle from any directory.
  This is necessary to replace a package without breaking any dependencies.``
  [bundle-name path &keys new-config]
  (def manifest (bundle/manifest bundle-name))
  (def config (get manifest :config @{}))
  (def s (sep))
  (assertf (= :directory (os/stat path :mode)) "local source %v not available" path)
  (def backup-dir (string (dyn *syspath*) s bundle-name ".backup"))
  (rmrf backup-dir)
  (def backup-bundle-source (bundle/pack bundle-name backup-dir true))
  (edefer (do
            (bundle/install backup-bundle-source :name bundle-name)
            (copyrf (string backup-bundle-source s "old-bundle") (bundle-dir bundle-name))
            (rmrf backup-bundle-source))
    (bundle-uninstall-unchecked bundle-name)
    (bundle/install path :name bundle-name ;(kvs config) ;(kvs new-config)))
  (rmrf backup-bundle-source)
  bundle-name)

(defn bundle/reinstall
  "Reinstall an existing bundle from the local source code."
  [bundle-name &keys new-config]
  (def manifest (bundle/manifest bundle-name))
  (def path (get manifest :local-source))
  (bundle/replace bundle-name path ;(kvs new-config))
  bundle-name)

(defn bundle/add-directory
  "Add a directory during an install relative to `(dyn *syspath*)`."
  [manifest dest &opt chmod-mode]
  (def files (get-files manifest))
  (def s (sep))
  (def absdest (string (dyn *syspath*) s dest))
  (unless (os/mkdir absdest)
    (if (and chmod-mode (not= (os/stat absdest :mode) chmod-mode))
      (errorf "collision at %s, directory already exists with different permissions" absdest)))
  (def absdest (os/realpath absdest))
  (array/push files absdest)
  (when chmod-mode
    (os/chmod absdest chmod-mode))
  (print "add " absdest)
  (def refcount-file (string absdest (sep) ".keep-" (get manifest :name))) # allow multiple bundles to share a package
  (spit refcount-file "")
  (array/push files refcount-file)
  absdest)

(defn bundle/whois
  "Given a file path, figure out which bundle installed it."
  [path]
  (var ret nil)
  (def rpath (os/realpath path))
  (each bundle-name (bundle/list)
    (def files (get (bundle/manifest bundle-name) :files []))
    (def has-file (index-of rpath files))
    (when has-file
      (set ret bundle-name)
      (break)))
  ret)

(defn bundle/add-file
  "Add a file during an install relative to `(dyn *syspath*)`."
  [manifest src &opt dest chmod-mode]
  (default dest src)
  (def files (get-files manifest))
  (def s (sep))
  (def absdest (string (dyn *syspath*) s dest))
  (when (os/stat absdest :mode)
    (errorf "collision at %s, file already exists" absdest))
  (copyfile src absdest)
  (def absdest (os/realpath absdest))
  (array/push files absdest)
  (when chmod-mode
    (os/chmod absdest chmod-mode))
  (print "add " absdest)
  absdest)

(defn bundle/add
  ``Add a file or directory during an install relative to `(dyn *syspath*)`.
  Added files and directories will be recorded in the bundle manifest such
  that they are properly tracked and removed during an upgrade or uninstall.``
  [manifest src &opt dest chmod-mode]
  (default dest src)
  (def s (sep))
  (def mode (os/stat src :mode))
  (if-not mode (errorf "file %s does not exist" src))
  (case mode
    :directory
    (let [absdest (bundle/add-directory manifest dest chmod-mode)]
      (each d (os/dir src) (bundle/add manifest (string src s d) (string dest s d) chmod-mode))
      absdest)
    :file (bundle/add-file manifest src dest chmod-mode)
    (errorf "bad path %s - file is a %s" src mode)))

(defn bundle/add-bin
  ``Add a file to the "bin" subdirectory of the current syspath. By default,
  files will be set to be executable.``
  [manifest src &opt filename chmod-mode]
  (def s (sep))
  (default filename (last (string/split s src)))
  (default chmod-mode 8r755)
  (os/mkdir (string (dyn *syspath*) s "bin"))
  (put manifest :has-exe true)
  (put manifest :has-bin-script true) # remove eventually
  (bundle/add-file manifest src (string "bin" s filename) chmod-mode))

(defn bundle/add-manpage
  ``Add a file to the man subdirectory of the current syspath. Files are
  copied inside a directory `mansec`. By default, `mansec` is "man1".``
  [manifest src &opt mansec]
  (def s (sep))
  (default mansec "man1")
  (def filename (last (string/split s src)))
  (os/mkdir (string (dyn *syspath*) s "man"))
  (os/mkdir (string (dyn *syspath*) s "man" s mansec))
  (put manifest :has-man true)
  (bundle/add-file manifest src (string "man" s mansec s filename)))

(defn bundle/update-all
  "Reinstall all bundles."
  [&keys configs]
  (each bundle (bundle/topolist)
    (bundle/reinstall bundle ;(kvs configs))))

# ---- documentation (boot.janet) -------------------------------------------------------
(defn doc-format
  `Reformat a docstring to wrap a certain width. Docstrings can either be plaintext
  or a subset of markdown. This allows a long single line of prose or formatted text to be
  a well-formed docstring. Returns a buffer containing the formatted text.`
  [str &opt width indent colorize]

  (default indent 4)
  (def max-width (- (or width (dyn *doc-width* 80)) 8))
  (def has-color (if (not= nil colorize)
                   colorize
                   (dyn *doc-color*)))

  # Terminal codes for emission/tokenization
  (def delimiters
    (if has-color
      {:code ["\e[97m" "\e[39m"]
       :italics ["\e[3m" "\e[23m"]
       :bold ["\e[1m" "\e[22m"]}
      {:code ["`" "`"]
       :italics ["*" "*"]
       :bold ["**" "**"]}))
  (def modes @{})
  (defn toggle-mode [mode]
    (def active (get modes mode))
    (def delims (get delimiters mode))
    (put modes mode (not active))
    (delims (if active 1 0)))

  # Parse state
  (var cursor 0) # indexes into string for parsing
  (var stack @[]) # return value for this block.

  # Traversal helpers
  (defn c [] (get str cursor))
  (defn cn [n] (get str (+ n cursor)))
  (defn c++ [] (let [ret (get str cursor)] (++ cursor) ret))
  (defn c+=n [n] (let [ret (get str cursor)] (+= cursor n) ret))
  # skip* functions return number of characters matched and advance the cursor.
  (defn skipwhite []
    (def x cursor)
    (while (= (c) (chr " ")) (++ cursor))
    (- cursor x))
  (defn skipline []
    (def x cursor)
    (while (let [y (c)] (and y (not= y (chr "\n")))) (++ cursor))
    (c++)
    (- cursor x))

  # Detection helpers - return number of characters matched
  (defn ul? []
    (let [x (c) x1 (cn 1)]
      (and
        (= x1 (chr " "))
        (or (= x (chr "*")) (= x (chr "-")))
        2)))
  (defn ol? []
    (def old cursor)
    (while (and (>= (c) (chr "0")) (<= (c) (chr "9"))) (c++))
    (let [c1 (c) c2 (cn 1) c* cursor]
      (set cursor old)
      (if (and (= c1 (chr ".")) (= c2 (chr " ")))
        (- c* cursor -2))))
  (defn fcb? [] (if (= (chr "`") (c) (cn 1) (cn 2)) 3))
  (defn nl? [] (= (chr "\n") (c)))

  # Parse helper
  # parse-* functions push nodes to `stack`, and return
  # the indentation they leave the cursor on.

  (var parse-blocks nil) # mutual recursion
  (defn getslice [from to]
    (def to (min to (length str)))
    (string/slice str from to))
  (defn push [x] (array/push stack x))

  (defn parse-list [bullet-check initial indent]
    (def temp-stack @[initial])
    (def old-stack stack)
    (set stack temp-stack)
    (var current-indent indent)
    (while (and (c) (>= current-indent indent))
      (def item-indent
        (when-let [x (bullet-check)]
          (c+=n x)
          (+ indent (skipwhite) x)))
      (unless item-indent
        (set current-indent (skipwhite))
        (break))
      (def item-stack @[])
      (set stack item-stack)
      (set current-indent (parse-blocks item-indent))
      (set stack temp-stack)
      (push item-stack))
    (set stack old-stack)
    (push temp-stack)
    current-indent)

  (defn add-codeblock [indent start end]
    (def replace-chunk (string "\n" (string/repeat " " indent)))
    (push @[:cb (string/replace-all replace-chunk "\n" (getslice start end))])
    (skipline)
    (skipwhite))

  (defn parse-fcb [indent]
    (c+=n 3)
    (skipline)
    (c+=n indent)
    (def start cursor)
    (var end cursor)
    (while (c)
      (if (fcb?) (break))
      (skipline)
      (set end cursor)
      (skipwhite))
    (add-codeblock indent start end))

  (defn parse-icb [indent]
    (var current-indent indent)
    (def start cursor)
    (var end cursor)
    (while (c)
      (skipline)
      (set end cursor)
      (set current-indent (skipwhite))
      (if (< current-indent indent) (break)))
    (add-codeblock indent start end))

  (defn tokenize-line [line]
    (def tokens @[])
    (def token @"")
    (var token-length 0)
    (defn delim [mode]
      (def d (toggle-mode mode))
      (if-not has-color (+= token-length (length d)))
      (buffer/push token d))
    (defn endtoken []
      (if (first token) (array/push tokens [(string token) token-length]))
      (buffer/clear token)
      (set token-length 0))
    (forv i 0 (length line)
      (def b (get line i))
      (cond
        (or (= b (chr "\n")) (= b (chr " "))) (endtoken)
        (= b (chr "`")) (delim :code)
        (not (modes :code))
        (cond
          (= b (chr `\`)) (do
                            (++ token-length)
                            (buffer/push token (get line (++ i))))
          (= b (chr "*"))
          (if (= (chr "*") (get line (+ i 1)))
            (do (++ i)
              (delim :bold))
            (delim :italics))
          (do (++ token-length) (buffer/push token b)))
        (do (++ token-length) (buffer/push token b))))
    (endtoken)
    (tuple/slice tokens))

  (set
    parse-blocks
    (fn parse-blocks [indent]
      (var new-indent indent)
      (var p-start nil)
      (var p-end nil)
      (defn p-line []
        (unless p-start
          (set p-start cursor))
        (skipline)
        (set p-end cursor)
        (set new-indent (skipwhite)))
      (defn finish-p []
        (when (and p-start (> p-end p-start))
          (push (tokenize-line (getslice p-start p-end)))
          (set p-start nil)))
      (while (and (c) (>= new-indent indent))
        (cond
          (nl?) (do (finish-p) (c++) (set new-indent (skipwhite)))
          (ul?) (do (finish-p) (set new-indent (parse-list ul? :ul new-indent)))
          (ol?) (do (finish-p) (set new-indent (parse-list ol? :ol new-indent)))
          (fcb?) (do (finish-p) (set new-indent (parse-fcb new-indent)))
          (>= new-indent (+ 4 indent)) (do (finish-p) (set new-indent (parse-icb new-indent)))
          (p-line)))
      (finish-p)
      new-indent))

  # Handle first line specially for defn, defmacro, etc.
  (when (= (chr "(") (in str 0))
    (skipline)
    (def first-line (string/slice str 0 (- cursor 1)))
    (def fl-open (if has-color "\e[97m" ""))
    (def fl-close (if has-color "\e[39m" ""))
    (push [[(string fl-open first-line fl-close) (length first-line)]]))

  (parse-blocks 0)

  # Emission state
  (def buf @"")
  (var current-column 0)

  # Emission
  (defn emit-indent [indent]
    (def delta (- indent current-column))
    (when (< 0 delta)
      (buffer/push buf (string/repeat " " delta))
      (set current-column indent)))

  (defn emit-nl [&opt indent]
    (buffer/push buf "\n")
    (set current-column 0))

  (defn emit-word [word indent &opt len]
    (def last-byte (last buf))
    (when (and
            last-byte
            (not= last-byte (chr "\n"))
            (not= last-byte (chr " ")))
      (buffer/push buf " ")
      (++ current-column))
    (default len (length word))
    (when (and indent (> (+ 1 current-column len) max-width))
      (emit-nl)
      (emit-indent indent))
    (buffer/push buf word)
    (+= current-column len))

  (defn emit-code
    [code indent]
    (def replacement (string "\n" (string/repeat " " (+ 4 indent))))
    (emit-indent (+ 4 indent))
    (buffer/push buf (string/replace-all "\n" replacement code))
    (if (= (chr "\n") (last code))
      (set current-column 0)
      (emit-nl)))

  (defn emit-node
    [el indent]
    (emit-indent indent)
    (if (tuple? el)
      (let [rep (string "\n" (string/repeat " " indent))]
        (each [word len] el
          (emit-word
            (string/replace-all "\n" rep word)
            indent
            len))
        (emit-nl))
      (case (first el)
        :ul (for i 1 (length el)
              (if (> i 1) (emit-indent indent))
              (emit-word "* " nil)
              (each subel (get el i) (emit-node subel (+ 2 indent))))
        :ol (for i 1 (length el)
              (if (> i 1) (emit-indent indent))
              (def lab (string/format "%d. " i))
              (emit-word lab nil)
              (each subel (get el i) (emit-node subel (+ (length lab) indent))))
        :cb (emit-code (get el 1) indent))))

  (each el stack
    (emit-nl)
    (emit-node el indent))

  buf)

(defn- print-index
  "Print bindings in the current environment given a filter function."
  [fltr]
  (def bindings (filter fltr (all-bindings)))
  (def dynamics (map describe (filter fltr (all-dynamics))))
  (print)
  (print (doc-format (string "Bindings:\n\n" (string/join bindings " ")) nil nil false))
  (print)
  (print (doc-format (string "Dynamics:\n\n" (string/join dynamics " ")) nil nil false))
  (print "\n    Use (doc sym) for more information on a binding.\n"))

(defn- print-module-entry
  [x]
  (def bind-type
    (string "    "
            (cond
              (x :redef) (type (in (x :ref) 0))
              (x :ref) (string :var " (" (type (in (x :ref) 0)) ")")
              (x :macro) :macro
              (x :module) (string :module " (" (x :kind) ")")
              (type (x :value)))
            "\n"))
  (def sm (x :source-map))
  (def d (x :doc))
  (print "\n\n"
         bind-type
         (when-let [[path line col] sm]
           (string "    " path (when (and line col) (string " on line " line ", column " col))))
         (when sm "\n")
         (if d (doc-format d) "\n    no documentation found.\n")
         "\n"))

(defn- print-special-form-entry
  [x]
  (print "\n\n"
         "    special form\n\n"
         "    (" x " ...)\n\n"
         "    See https://janet-lang.org/docs/specials.html\n\n"))

(defn doc*
  "Get the documentation for a symbol in a given environment. Function form of `doc`."
  [&opt sym]

  (cond
    (string? sym)
    (print-index (fn [x] (string/find sym x)))

    sym
    (do
      (def x (dyn sym))
      (if (not x)
        (if (index-of sym '[break def do fn if quasiquote quote
                            set splice unquote upscope var while])
          (print-special-form-entry sym)
          (do
            (def [fullpath mod-kind] (module/find (string sym)))
            (if-let [mod-env (in module/cache fullpath)]
              (print-module-entry {:module true
                                   :kind mod-kind
                                   :source-map [fullpath nil nil]
                                   :doc (in mod-env :doc)})
              (print "symbol " sym " not found."))))
        (print-module-entry x)))

    # else
    (print-index identity)))

(defmacro doc
  ``
  Shows documentation for `what` or lists binding names. If `what` is
  a symbol, shows documentation for that symbol. If `what` is a
  string, shows all lexical and dynamic binding names in the current
  environment containing the string. If `what` is not provided, shows
  all binding names.
  ``
  [&opt what]
  ~(,doc* ',what))

(defn doc-of
  `Searches all loaded modules in module/cache for a given binding and prints out its documentation.
  This does a search by value instead of by name. Returns nil.`
  [x]
  (var found false)
  (loop [module-set :in [[root-env] module/cache]
         module :in module-set
         value :in module]
    (let [check (or (get value :ref) (get value :value))]
      (when (= check x)
        (print-module-entry value)
        (set found true)
        (break))))
  (if-not found
    (print "documentation for value " x " not found.")))

# ---- cli-main (boot.janet) -------------------------------------------------------------
(defn- getenv-alias [env-var]
  (def x (os/getenv env-var))
  (if (= x "") nil x))   # empty string is coerced to nil
(defn- run-main
  [env subargs]
  (when-let [main (module/value env 'main true)]
    (def guard (if (get env :debug) :ydt :y))
    (defn wrap-main [&]
      (main ;subargs))
    (def f (fiber/new wrap-main guard env))
    (var res nil)
    (while (fiber/can-resume? f)
      (set res (resume f res))
      (when (not= :dead (fiber/status f))
        ((debugger-on-status env) f res)))
    (break true))
  false)
# ---- cli-main (boot.janet) -------------------------------------------------------------
(defn- getenv-alias [env-var &opt dflt]
  (def x (os/getenv env-var dflt))
  (if (= x "") nil x))   # empty string is coerced to nil
(defn- run-main
  [env subargs]
  (when-let [main (module/value env 'main true)]
    (def guard (if (get env :debug) :ydt :y))
    (defn wrap-main [&]
      (main ;subargs))
    (def f (fiber/new wrap-main guard env))
    (var res nil)
    (while (fiber/can-resume? f)
      (set res (resume f res))
      (when (not= :dead (fiber/status f))
        ((debugger-on-status env) f res)))
    (break true))
  false)
(def- long-to-short
  "map long options to short options"
  {"-help" "h"
   "-version" "v"
   "-stdin" "s"
   "-eval" "e"
   "-expression" "E"
   "-debug" "d"
   "-repl" "r"
   "-noprofile" "R"
   "-persistent" "p"
   "-quiet" "q"
   "-flycheck" "k"
   "-syspath" "m"
   "-compile" "c"
   "-image" "i"
   "-nocolor" "n"
   "-color" "N"
   "-library" "l"
   "-tool" "t"
   "-install" "b"
   "-reinstall" "B"
   "-uninstall" "u"
   "-update-all" "U"
   "-list" "L"
   "-prune" "P"
   "-lint-warn" "w"
   "-bundle-hook" "z"
   "-lint-error" "x"})

(defn- apply-color
  [colorize]
  (setdyn *pretty-format* (if colorize "%.20Q" "%.20q"))
  (setdyn *err-color* (if colorize true))
  (setdyn *doc-color* (if colorize true)))

(defn- getstdin [prompt buf _]
  (file/write stdout prompt)
  (file/flush stdout)
  (file/read stdin :line buf))

(defn cli-main
  `Entrance for the Janet CLI tool. Call this function with the command line
  arguments as an array or tuple of strings to invoke the CLI interface.`
  [args]

  (setdyn *args* args)

  (var should-repl nil)
  (var no-file true)
  (var quiet false)
  (var raw-stdin false)
  (var handleopts true)
  (var exit-on-error true)
  (var compile-only false)
  (var expect-image false)

  (when-let [jp (getenv-alias "JANET_PATH")]
    (def path-sep (if (index-of (os/which) [:windows :mingw]) ";" ":"))
    (def paths (string/split path-sep jp))
    (loop [i :down-to [(- (length paths) 1) 1]]
      (module/add-syspath (get paths i)))
    (setdyn *syspath* (first paths)))
  (if-let [jprofile (getenv-alias "JANET_PROFILE")] (setdyn *profilepath* jprofile))
  (apply-color
    (and
      (not (getenv-alias "NO_COLOR"))
      (os/isatty stdout)
      (os/isatty stderr)))

  (defn- get-lint-level
    [i]
    (def x (in args (+ i 1)))
    (or (scan-number x) (keyword x)))

  # Flag handlers
  (def handlers
    {"h" (fn [&]
           (print "usage: " (dyn *executable* "janet") " [options] script args...")
           (print
             ```
             Options are:
               --help (-h)             : Show this help
               --version (-v)          : Print the version string
               --stdin (-s)            : Use raw stdin instead of getline like functionality
               --eval (-e) code        : Evaluate some code for side effects
               --expression (-E) code arguments... : Evaluate an expression as a short-fn with arguments
               --debug (-d)            : Set the debug flag in the REPL
               --repl (-r)             : Enter the REPL after running all scripts
               --noprofile (-R)        : Disables loading profile.janet when JANET_PROFILE is present
               --persistent (-p)       : Keep on executing if there is a top-level error (persistent)
               --quiet (-q)            : Hide logo (quiet)
               --flycheck (-k)         : Compile scripts but do not execute (flycheck)
               --syspath (-m) syspath  : Set system path for loading global modules
               --compile (-c) source output : Compile janet source code into an image
               --image (-i)            : Load the script argument as an image file instead of source code
               --nocolor (-n)          : Disable ANSI color output in the REPL
               --color (-N)            : Enable ANSI color output in the REPL
               --library (-l) lib      : Use a module before processing more arguments
               --tool (-t) lib args... : Use a module before processing more arguments, and then call it's `main` function
               --lint-warn (-w) level  : Set the lint warning level - default is "normal"
               --lint-error (-x) level : Set the lint error level - default is "none"
               --install (-b) dirpath  : Install a bundle from a directory
               --reinstall (-B) name   : Reinstall a bundle by bundle name
               --uninstall (-u) name   : Uninstall a bundle by bundle name
               --update-all (-U)       : Reinstall all installed bundles
               --prune (-P)            : Uninstall all bundles that are orphaned
               --list (-L)             : List all installed bundles
               --do-hook (-z) hooks... : Run software lifecycle hooks from the ./bundle module
               --                      : Stop handling options
             ```)
           (os/exit 0)
           1)
     "v" (fn [&] (print janet/version "-" janet/build) (os/exit 0) 1)
     "s" (fn [&] (set raw-stdin true) (set should-repl true) 1)
     "r" (fn [&] (set should-repl true) 1)
     "p" (fn [&] (set exit-on-error false) 1)
     "q" (fn [&] (set quiet true) 1)
     "i" (fn [&] (set expect-image true) 1)
     "k" (fn [&] (set compile-only true) (set exit-on-error false) 1)
     "n" (fn [&] (apply-color false) 1)
     "N" (fn [&] (apply-color true) 1)
     "m" (fn [i &] (setdyn *syspath* (in args (+ i 1))) 2)
     "c" (fn :c-switch [i &]
           (def path (in args (+ i 1)))
           (def e (dofile path))
           (def output-path
             (if (< (+ i 2) (length args))
               (in args (+ i 2))
               (string
                 (if (string/has-suffix? ".janet" path) (string/slice path 0 -7) path)
                 ".jimage")))
           (spit output-path (make-image e))
           (set no-file false)
           3)
     "-" (fn [&] (set handleopts false) 1)
     "l" (fn :l-switch [i &]
           (import* (in args (+ i 1))
                    :prefix "" :exit exit-on-error)
           2)
     "z" (fn :z-switch [i &]
           (set no-file false)
           (def m (require "./bundle" :exit exit-on-error))
           (for j (inc i) (length args)
             (def hook (module/value m (symbol (get args j))))
             (unless hook (errorf "no hook found for %V" (get args j)))
             (hook))
           math/inf)
     "t" (fn :t-switch [i &]
           (set should-repl false)
           (set no-file false)
           (def lib (in args (+ i 1)))
           (def tool-env (require lib :exit exit-on-error))
           (def subargs (tuple/slice args (+ i 2)))
           (put tool-env *args* subargs)
           (assertf (run-main tool-env subargs) "no main found for module %s" lib)
           math/inf)
     "e" (fn :e-switch [i &]
           (set no-file false)
           (eval-string (in args (+ i 1)))
           2)
     "E" (fn :E-switch [i &]
           (set no-file false)
           (def subargs (array/slice args (+ i 2)))
           (def src ~(short-fn ,(parse (in args (+ i 1))) E-expression))
           (def thunk (compile src))
           (if (function? thunk)
             ((thunk) ;subargs)
             (error (get thunk :error)))
           math/inf)
     "b" (fn [i &] (bundle/install (in args (+ i 1))) (set no-file false) (if (= nil should-repl) (set should-repl false)) 2)
     "B" (fn [i &] (bundle/reinstall (in args (+ i 1))) (set no-file false) (if (= nil should-repl) (set should-repl false)) 2)
     "u" (fn [i &] (bundle/uninstall (in args (+ i 1))) (set no-file false) (if (= nil should-repl) (set should-repl false)) 2)
     "P" (fn [i &] (bundle/prune) (set no-file false) (if (= nil should-repl) (set should-repl false)) 1)
     "U" (fn [i &] (bundle/update-all) (set no-file false) (if (= nil should-repl) (set should-repl false)) 1)
     "L" (fn [i &] (each l (bundle/list) (print l)) (set no-file false) (if (= nil should-repl) (set should-repl false)) 1)
     "d" (fn [&] (setdyn *debug* true) (setdyn *redef* true) 1)
     "w" (fn [i &] (setdyn *lint-warn* (get-lint-level i)) 2)
     "x" (fn [i &] (setdyn *lint-error* (get-lint-level i)) 2)
     "R" (fn [&] (setdyn *profilepath* nil) 1)})

  (defn- dohandler [n i &]
    (def h (in handlers (get long-to-short n n)))
    (if h (h i handlers) (do (print "unknown flag -" n) ((in handlers "h")))))

  # Process arguments
  (var i 0)
  (def lenargs (length args))
  (while (< i lenargs)
    (def arg (in args i))
    (if (and handleopts (= "-" (string/slice arg 0 1)))
      (+= i (dohandler (string/slice arg 1) i))
      (do
        (def subargs (array/slice args i))
        (set no-file false)
        (if expect-image
          (do
            (def env (load-image (slurp arg)))
            (put env *args* subargs)
            (run-main env subargs))
          (do
            (def env (make-env))
            (put env *args* subargs)
            (if compile-only
              (flycheck arg :exit exit-on-error :env env)
              (do
                (dofile arg :exit exit-on-error :env env)
                (run-main env subargs)))))
        (set i lenargs))))

  (if (or should-repl no-file)
    (if
      compile-only (flycheck stdin :source :stdin :exit exit-on-error)
      (do
        (if-not quiet
          (print "Janet " janet/version "-" janet/build " " (os/which) "/" (os/arch) "/" (os/compiler) " - '(doc)' for help"))
        (flush)
        (def env (make-env))
        (defn getprompt [p]
          (when-let [custom-prompt (get env *repl-prompt*)] (break (custom-prompt p)))
          (def [line] (parser/where p))
          (string "repl:" line ":" (parser/state p :delimiters) "> "))
        (def getter (if raw-stdin getstdin getline))
        (defn getchunk [buf p]
          (getter (getprompt p) buf env))
        (when-let [profile.janet (dyn *profilepath*)]
          (dofile profile.janet :exit true :env env)
          (put env *current-file* nil))
        (repl getchunk nil env)))))

# The table of boot.janet's macros, by name, installed once (lower.sls, core-registrations).
(defn- macex-boot-macros []
  (def boot @{})
  (defn each-of [kind] (fn [binding x & body] (macex-each-template binding x kind body)))
  (defn assign [op] (fn [x & ns] ~(set ,x (,op ,x ,;ns))))
  (defn collect [init add]
    (fn [head & body]
      (def $accum (gensym))
      (macex-check-body body)
      ~(do (def ,$accum ,(init)) (as-macro ,(boot 'loop) ,head (,add ,$accum (do ,;body))) ,$accum)))
  (defn with-lock [acq rel] (fn [lock & body] (macex-acquire-release acq rel lock body)))
  (each [name f]
    [['defn macex-defn]
     ['defmacro (fn [name & more] (macex-defn name :macro ;more))]
     ['as-macro (fn [f & args] (f ;args))]
     ['defmacro- (fn [name & more] (macex-defn name :macro :private ;more))]
     ['defn- (fn [name & more] (macex-defn name :private ;more))]
     ['def- (fn [name & more] ~(def ,name :private ,;more))]
     ['var- (fn [name & more] ~(var ,name :private ,;more))]
     ['toggle (fn [value] ~(set ,value (,not ,value)))]
     ['++ (fn [x] ~(set ,x (,+ ,x ,1)))]
     ['-- (fn [x] ~(set ,x (,- ,x ,1)))]
     ['+= (assign +)] ['-= (assign -)] ['*= (assign *)] ['/= (assign /)] ['%= (assign %)]
     ['assert macex-assert]
     ['defdyn macex-defdyn]
     ['assertf (fn [x fmt & args]
                 (def v (gensym))
                 ~(do
                    (def ,v ,x)
                    (if ,v
                      ,v
                      (,errorf ,fmt ,;args))))]
     ['default (fn [sym val] ~(def ,sym :shadow (if (,= nil ,sym) ,val ,sym)))]
     ['comment (fn [&] nil)]
     ['if-not (fn [condition then &opt else] ~(if ,condition ,else ,then))]
     ['when (fn [condition & body] ~(if ,condition (do ,;body)))]
     ['unless (fn [condition & body] ~(if ,condition nil (do ,;body)))]
     ['cond macex-cond] ['case macex-case] ['let macex-let] ['protect macex-protect]
     ['and macex-and] ['or macex-or] ['try macex-try] ['with-syms macex-with-syms]
     ['defer (fn [form & body] (macex-defer-impl :defer form body))]
     ['edefer macex-edefer] ['prompt macex-prompt] ['chr macex-chr]
     ['label (fn [name & body]
               ~(do
                  (def ,name @"")
                  ,(macex-prompt name ;body)))]
     ['with macex-with] ['if-let macex-if-let]
     ['when-with (fn [[binding ctor dtor] & body]
                   ~(as-macro ,(boot 'if-let) [,binding ,ctor]
                              ,(macex-defer-impl :when-with [(or dtor :close) binding] body)))]
     ['if-with (fn [[binding ctor dtor] truthy &opt falsey]
                 ~(as-macro ,(boot 'if-let) [,binding ,ctor]
                            ,(macex-defer-impl :if-with [(or dtor :close) binding] [truthy])
                            ,falsey))]
     ['forv (fn [i start stop & body] (macex-for-var-template i start stop 1 < + body))]
     ['for (fn [i start stop & body] (macex-for-template i start stop 1 < + body))]
     ['eachk (each-of :keys)] ['eachp (each-of :pairs)] ['each (each-of :each)]
     ['repeat (fn [n & body]
                (def iter (gensym))
                ~(do (var ,iter ,n) (while (,> ,iter 0) ,;body (as-macro ,(boot '--) ,iter))))]
     ['forever (fn [& body] ~(while true ,;body))]
     ['loop (fn [head & body] (macex-loop1 boot body head 0))]
     ['seq (collect (fn [] @[]) array/push)]
     ['catseq (collect (fn [] @[]) array/concat)]
     ['tabseq (fn [head key-body & value-body]
                (def $accum (gensym))
                ~(do (def ,$accum @{}) (as-macro ,(boot 'loop) ,head (,put ,$accum ,key-body (do ,;value-body))) ,$accum))]
     ['generate (fn [head & body]
                  (macex-check-body body)
                  ~(,fiber/new (fn :generate [] (as-macro ,(boot 'loop) ,head (,yield (do ,;body)))) :yi))]
     ['coro (fn [& body] (tuple fiber/new (tuple 'fn :coro '[] ;body) :yi))]
     ['fiber-fn (fn [flags & body] (tuple fiber/new (tuple 'fn :fiber-fn '[] ;body) flags))]
     ['when-let (fn [bindings & body] ~(as-macro ,(boot 'if-let) ,bindings (do ,;body)))]
     ['juxt macex-juxt] ['tracev macex-tracev]
     ['-> (macex-thread false)] ['->> (macex-thread true)]
     ['-?> (macex-short-thread boot false)] ['-?>> (macex-short-thread boot true)]
     ['as-> (macex-as 'let)] ['as?-> (macex-as (symbol "if-let"))]
     ['with-dyns macex-with-dyns]
     ['with-env (fn [env & body] ~(,resume (,fiber/new (fn :with-env [] ,;body) : ,env)))]
     ['with-vars macex-with-vars] ['match macex-match]
     ['varfn (fn [name & body]
               (def [_ fbody metadata] (macex-varfn name ;body))
               (def entry (gensym))
               (def old-entry (gensym))
               (def f (gensym))
               ~(as-macro ,(boot 'let) [,old-entry (,dyn ',name)]
                          (def ,entry (as-macro ,(boot 'or) ,old-entry @{:ref @[nil]}))
                          (,setdyn ',name ,entry)
                          (def ,f ,fbody)
                          (,put-in ,entry [:ref 0] ,f)
                          (,merge-into ,entry ',metadata)
                          ,f))]
     ['short-fn macex-short-fn]
     ['comptime (fn [x] (eval x))]
     ['compif (fn [cnd tru &opt fals] (if (eval cnd) tru fals))]
     ['compwhen (fn [cnd & body] (if (eval cnd) ~(upscope ,;body)))]
     ['import macex-import]
     ['use (fn [& modules]
             (def imports @[])
             (each m modules (array/push imports ~(,import* ,(string m) :prefix "")))
             ~(do ,;imports))]
     ['doc (fn [&opt what] ~(,doc* ',what))]
     ['ev/spawn (fn [& body] ~(,ev/go (fn :spawn [&] ,;body)))]
     ['ev/do-thread (fn [& body] ~(,ev/thread (fn :do-thread [&] ,;body)))]
     ['ev/spawn-thread (fn [& body] ~(,ev/thread (fn :spawn-thread [&] ,;body) nil :n))]
     ['ev/with-lock (with-lock ev/acquire-lock ev/release-lock)]
     ['ev/with-rlock (with-lock ev/acquire-rlock ev/release-rlock)]
     ['ev/with-wlock (with-lock ev/acquire-wlock ev/release-wlock)]
     ['ev/with-deadline (fn [sec & body]
                          (def f (gensym))
                          ~(as-macro ,(boot 'let) [,f (as-macro ,(boot 'coro) ,;body)]
                                     (,ev/deadline ,sec nil ,f)
                                     (,resume ,f)))]
     ['ev/gather (fn [& bodies]
                   (def thunks @[])
                   (each body bodies (array/push thunks ~(fn :ev/gather [] ,body)))
                   ~(,ev/go-gather ,thunks))]
     ['delay macex-delay]]
    (put boot name f))
  boot)
