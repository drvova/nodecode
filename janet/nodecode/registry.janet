# registry.janet -- the versioned runtime registry: every evolvable
# definition, its history, its hooks, the floor, held definitions and
# transactions.
#
# SPDX-License-Identifier: MIT
#
# Janet resolves a `def` binding at compile time, so a closure compiled
# against an old definition keeps calling it forever.  Live replacement
# therefore needs explicit indirection: every evolvable definition is a
# `var`, whose binding holds a ref (a one-slot array) that compiled code
# dereferences at each call.  The registry owns that ref.  Shipped modules
# declare evolvables with `defl`; the eval environment receives the very
# same binding tables, so a redefinition written by the agent is seen at
# once by the shipped code that calls it.
#
# A name's live value is its base definition wrapped by its hooks, in key
# order.  Redefining changes the base and re-wraps; a hook survives a
# redefinition.  Every change is a version; `revert!` walks back.
#
# The floor: names marked :floor (the store, the loader, the lock) refuse
# redefinition once the floor is engaged at boot.  They may still be hooked.
# The floor guards against accidents, not adversaries: agent code that runs
# in-process has host authority.  Isolation of untrusted code is the job of
# sandbox.janet, which runs it in a separate, capability-dropped process.
#
# Held definitions: a redefinition of a function that is on the stack of a
# running turn goes live at once but is held -- written to the layer only
# after it has been entered and has returned once.  If that first run
# raises, the previous definition is restored and the failure reported.

(import ./util)

(def cancel-signal
  "The error value a cancelled turn raises; never counts as a failed run."
  :nodecode/cancelled)

(def state
  @{:defs @{}            # symbol -> entry
    :floor false         # engaged at boot
    :env nil             # the eval environment, built at runtime
    :watch @[]           # fibers whose stacks make a name held
    :journal nil         # undo thunks of the open transaction
    :listeners @[]})     # (fn [event-kind entry info]) on every change

(defn- notify [kind entry &opt info]
  (each f (state :listeners)
    (try (f kind entry info) ([e] (eprint "registry listener: " e)))))

(defn on-change [f] (array/push (state :listeners) f) f)

# -------------------------------------------------------------- arity

(defn arity
  "[min max vararg] of a Janet function, or nil for a C function."
  [f]
  (when (function? f)
    (def d (disasm f))
    [(d :min-arity) (d :max-arity) (d :vararg)]))

(defn arity-compatible?
  "Whether NEW accepts every call OLD accepted."
  [old new]
  (def a (arity old))
  (def b (arity new))
  (or (nil? a) (nil? b)
      (and (<= (b 0) (a 0))
           (or (b 2) (and (not (a 2)) (>= (b 1) (a 1)))))))

# -------------------------------------------------------------- entries

(defn entry [name] (get-in state [:defs (symbol name)]))

(defn- binding-value [b]
  (if (b :ref) (get (b :ref) 0) (b :value)))

(defn- set-binding! [b v]
  (if (b :ref) (put (b :ref) 0 v) (put b :value v)))

(defn compose
  "BASE wrapped by HOOKS (sorted by key): each hook is (fn [next & args])."
  [base hooks]
  (var f base)
  (each h (sort-by |($ :key) (values hooks))
    (let [inner f hookfn (h :fn)]
      (set f (fn hooked [& args] (hookfn inner ;args)))))
  f)

(defn- journal! [undo]
  (when-let [j (state :journal)] (array/push j undo)))

(defn- install!
  "Recompute ENTRY's live value from its base and hooks."
  [e]
  (def v (if (and (function? (e :base)) (not (empty? (e :hooks))))
           (compose (e :base) (e :hooks))
           (e :base)))
  (set-binding! (e :binding) v)
  v)

(defn reinstall!
  "Recompute ENTRY's live value from its base and hooks, after its fields
  were set from outside (a snapshot's restore sets them whole)."
  [e]
  (install! e))

(defn adopt
  "Register a shipped definition: NAME bound by BINDING (a var binding
  table). Called by `defl` at module load."
  [name binding &named floor hash module kind docstring]
  (def name (symbol name))
  (def base (binding-value binding))
  (def e @{:name name
           :binding binding
           :kind (or kind (cond (function? base) :fn :value))
           :floor (truthy? floor)
           :module module
           :shipped {:value base :hash hash}
           :base base
           :hooks @{}
           :versions @[@{:value base :origin :shipped :at (util/iso-time) :hash hash}]})
  (put-in state [:defs name] e)
  (when-let [env (state :env)] (put env name binding))
  e)

(defmacro defl
  "Define an evolvable (live-replaceable) function or value in a shipped
  module. Options before the value: :floor marks kernel material, strings
  are documentation.  (defl name [args] body...) defines a function;
  (defl name :value expr) a value."
  [name & more]
  (var floor false)
  (var docstring nil)
  (var value-form false)
  (var i 0)
  (while (and (< i (length more)) (or (keyword? (more i)) (string? (more i))))
    (def m (more i))
    (cond (= m :floor) (set floor true)
          (= m :value) (set value-form true)
          (string? m) (set docstring m))
    (++ i))
  (def body (slice more i))
  (def value (if value-form (first body) ~(fn ,name ,;body)))
  (def hash (util/sha256-hex (string/format "%j" [name ;body])))
  ~(upscope
     (var ,name ,;(if docstring [docstring] []) ,value)
     (,adopt ',name (dyn ',name) :floor ,floor :hash ,hash
             :module (dyn :current-file) :docstring ,docstring)))

# -------------------------------------------------------------- the floor

(defn engage-floor! [] (put state :floor true))
(defn floor-engaged? [] (state :floor))
(defn lower-floor! [] (put state :floor false))
(defn floor? [name] (when-let [e (entry name)] (e :floor)))

# ------------------------------------------------------------ transactions

(defn transact
  "Run F; if it raises, undo every registry change it made, in reverse,
  and re-raise.  Nested transactions join the outer one."
  [f]
  (if (state :journal) (f)
    (do
      (def j @[])
      (put state :journal j)
      (def [ok v fib]
        (try [true (f) nil]
          ([err fib] [false err fib])))
      (put state :journal nil)
      (if ok v
        (do
          (each undo (reverse j) (try (undo) ([e] (eprint "undo failed: " e))))
          (propagate v fib))))))

# ------------------------------------------------------------ held names

(defn watch-fiber [f] (array/push (state :watch) f) f)
(defn unwatch-fiber [f] (put state :watch (filter |(not= $ f) (state :watch))))

(defn on-stack-names
  "Names of every function on the stacks of the watched fibers."
  []
  (def names @{})
  # Never inside `try`: try runs its body in a fiber of its own, whose
  # stack would hide the caller's.
  (def me (fiber/current))
  (each f (distinct [;(state :watch) (fiber/root) me])
    (unless (= :dead (fiber/status f))
      (each fr (debug/stack f) (when (fr :name) (put names (fr :name) true)))))
  names)

(defn held? [name]
  (def e (entry name))
  (and e (= :fn (e :kind)) ((on-stack-names) (string name))))

(defn held-definitions []
  (seq [e :in (values (state :defs)) :when (e :probation)]
    {:name (e :name) :since ((e :probation) :at)}))

# --------------------------------------------------------------- changes

(defn- record-version! [e v info]
  (array/push (e :versions) (merge @{:value v :at (util/iso-time)} info))
  (when (> (length (e :versions)) 32)
    (array/remove (e :versions) 1)))

(defn- probation-wrapper
  "NEW in probation: its first completed run commits it (ON-COMMIT); a
  first run that raises restores OLD (ON-FAIL) and re-raises."
  [e new old on-commit on-fail]
  (var settled false)
  (fn probation [& args]
    (if settled (new ;args)
      (try
        (let [r (new ;args)]
          (unless settled
            (set settled true)
            (put e :probation nil)
            (when (= (e :base) probation) (put e :base new) (install! e))
            (on-commit))
          r)
        ([err fib]
          (unless (or settled (= err cancel-signal))
            (set settled true)
            (put e :probation nil)
            (put e :base old)
            (install! e)
            (record-version! e old {:origin :restored :reason (string err)})
            (on-fail err))
          (propagate err fib))))))

(defn define!
  "Bind NAME to VALUE in the eval environment, replacing any earlier
  definition through its ref.  Returns {:status :live|:held :entry e}.
  Raises when NAME is floor material under an engaged floor, or when a held
  function's replacement could not take its callers' calls.
  ON-COMMIT runs when the definition may be kept: at once, or after a held
  definition's first successful run.  ON-FAIL receives a held definition's
  first-run error."
  [name value &named kind origin form session on-commit on-fail macro]
  (def name (symbol name))
  (def env (state :env))
  (var e (entry name))
  (when (and e (e :floor) (state :floor))
    (error (string name " is floor material: the kernel is locked (lower-floor to change it)")))
  (default on-commit (fn []))
  (default on-fail (fn [_]))
  (cond
    # A brand-new name: a fresh var binding in the eval environment.
    (nil? e)
    (let [binding (if macro @{:value value :macro true} @{:ref @[value]})
          prior (when env (in env name))]
      (when env (put env name binding))
      (set e @{:name name :binding binding
               :kind (or kind (cond macro :macro (function? value) :fn :value))
               :floor false :shipped nil :base value :hooks @{}
               :versions @[@{:value value :origin (or origin :eval) :at (util/iso-time) :form form :session session}]})
      (put-in state [:defs name] e)
      (journal! (fn []
                  (put-in state [:defs name] nil)
                  (when env (put env name prior))))
      (on-commit)
      {:status :live :entry e})
    # A macro: macros expand at compile time; no ref to update.
    macro
    (let [old (e :base)]
      (put e :base value)
      (put (e :binding) :value value)
      (put (e :binding) :macro true)
      (record-version! e value {:origin (or origin :eval) :form form :session session})
      (journal! (fn [] (put e :base old) (put (e :binding) :value old)))
      (on-commit)
      {:status :live :entry e})
    # A redefinition.
    (let [old (e :base)
          is-held (and (function? old) (function? value) (held? name))]
      (when (and is-held (not (arity-compatible? old value)))
        (error (string name " is running and its new parameter list cannot take its callers' calls; "
                       "give the new function a name of its own")))
      (put e :kind (or kind (if (function? value) :fn :value)))
      (record-version! e value {:origin (or origin :eval) :form form :session session})
      (journal! (fn [] (put e :base old) (put e :probation nil) (install! e)))
      (if is-held
        (do
          (put e :probation @{:at (util/iso-time) :old old})
          (put e :base (probation-wrapper e value old on-commit on-fail))
          (install! e)
          (notify :held e)
          {:status :held :entry e})
        (do
          (put e :base value)
          (install! e)
          (on-commit)
          (notify :defined e)
          {:status :live :entry e})))))

(defn add-hook!
  "Run HOOK, (fn [next & args]), around every call of NAME, under KEY."
  [name key hook]
  (def e (or (entry name) (error (string "no definition named " name " to hook"))))
  (unless (function? (e :base)) (error (string name " is not a function")))
  (def old (get-in e [:hooks key]))
  (put-in e [:hooks key] {:key key :fn hook})
  (journal! (fn [] (put-in e [:hooks key] old) (install! e)))
  (install! e)
  (notify :hooked e key)
  e)

(defn remove-hook! [name key]
  (def e (or (entry name) (error (string "no definition named " name))))
  (def old (get-in e [:hooks key]))
  (put-in e [:hooks key] nil)
  (journal! (fn [] (put-in e [:hooks key] old) (install! e)))
  (install! e)
  (notify :unhooked e key)
  (not (nil? old)))

(defn revert!
  "Put back NAME's previous definition, or the one this process booted with."
  [name]
  (def e (or (entry name) (error (string "no definition named " name))))
  (def vs (e :versions))
  (when (< (length vs) 2) (error (string name " has no earlier definition")))
  (array/pop vs)
  (def prev (last vs))
  (put e :probation nil)
  (put e :base (prev :value))
  (install! e)
  (notify :reverted e)
  (prev :value))

(defn forget!
  "Remove NAME's agent definition: a shipped name returns to its shipped
  value, any other leaves the environment."
  [name]
  (def name (symbol name))
  (def e (or (entry name) (error (string "no definition named " name))))
  (when (and (e :floor) (state :floor)) (error (string name " is floor material")))
  (if-let [shipped (e :shipped)]
    (do (put e :base (shipped :value)) (put e :hooks @{}) (install! e)
        (record-version! e (shipped :value) {:origin :shipped}))
    (let [b (e :binding)]
      # Code compiled against the name still holds its ref: make it answer
      # that the name is gone rather than run the forgotten body.
      (set-binding! b (if (function? (e :base))
                        (fn forgotten [& _] (error (string name " is forgotten")))
                        nil))
      (put-in state [:defs name] nil)
      (when-let [env (state :env)] (put env name nil))))
  (notify :forgotten e)
  true)

(defn value [name] (when-let [e (entry name)] (binding-value (e :binding))))

(defn names [] (sort (map string (keys (state :defs)))))
