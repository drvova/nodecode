# janetc-specific: disasm of native functions and their gensym/arity-only views differ from Janet.
# disasm of natively compiled functions: their source forms are compiled to bytecode by
# the port of Janet's compiler, and asm of the result runs in the bytecode interpreter.
(defn rt [f & args] (apply (asm (disasm f)) args))

# Closures capture the enclosing frame (environments).
(def adder (fn [x] (fn [y] (+ x y))))
(pp (disasm adder :bytecode))
(pp (in (in (disasm adder :defs) 0) :environments))
(pp (in (in (disasm adder :defs) 0) :symbolmap))
(pp (((asm (disasm adder)) 10) 37))

# Locals, nested scopes and the symbol map.
(defn locals [arg]
  (def x 10)
  (do (def y 20) (def z 30) (+ x y z arg)))
(pp (disasm locals :bytecode))
(pp (disasm locals :symbolmap))
(pp (rt locals 1))

# Arity and parameter kinds.
(defn params [a &opt b & more] [a b more])
(pp (map |(disasm params $) [:arity :min-arity :max-arity :vararg]))
(pp (rt params 1))
(pp (rt params 1 2 3 4))

# Control flow: if, while, break, var/set and the macros janetc lowers itself.
(defn loops [n]
  (var acc 0)
  (var i 0)
  (while (< i n)
    (if (= i 7) (break))
    (set acc (+ acc i))
    (++ i))
  acc)
(pp (rt loops 5))
(pp (rt loops 100))
(defn sums [xs]
  (var s 0)
  (each x xs (+= s x))
  (for i 0 3 (+= s i))
  (let [a 1 b 2] (+= s (* a b)))
  (cond (> s 100) :big (> s 10) :medium :small))
(pp (rt sums [1 2 3 4]))
(pp (rt sums [100]))
(defn logic [a b] [(and a b) (or a b) (when a :w) (unless a :u) (case b 1 :one 2 :two :other)])
(pp (rt logic 1 2))
(pp (rt logic false nil))

# A closure made inside a while loop turns the loop into a tail-recursive function.
(defn closures [n]
  (def fs @[])
  (var i 0)
  (while (< i n)
    (def j i)
    (array/push fs (fn [] (* j j)))
    (++ i))
  (map (fn [f] (f)) fs))
(pp (rt closures 4))
(pp (length (disasm closures :defs)))

# Destructuring, data constructors, quasiquote, splices and calls.
(defn data [[a b] {:c c} & rest]
  [a b c @[a ;rest] {:sum (+ a b)} ~(a ,a ,;rest) (string "x" c) (length rest)])
(pp (rt data [1 2] {:c "C"} 3 4))
(defn named [&named x y] [x y])
(pp (rt named :y 2 :x 1))
(pp (rt (fn [x] (-> x (+ 1) (* 2))) 3))

# Global defs are constants; core arithmetic compiles to instructions.
(def base 100)
(defn useglobal [x] (+ base x))
(pp (disasm useglobal :bytecode))
(pp (disasm useglobal :constants))
(pp (rt useglobal 1))

# try is expanded as boot.janet's macro (see disasm-macros.janet for the other forms).
(defn uses-try [x] (try (error x) ([e] e)))
(pp (rt uses-try :x))
# A closure from a short-fn; its symbols have generated names.
(defn make-short [] |(+ $ 1))
(def short (disasm (make-short)))
(pp (map short [:name :arity :max-arity :vararg :bytecode :slotcount :sourcemap]))
