# freeze.janet -- the organism's evolved state frozen into bytes and thawed
# back, exactly: what a snapshot (images.janet) and a warm launch image
# (launch.janet) are made of.
#
# SPDX-License-Identifier: MIT
#
# Upstream freezes the whole SBCL heap with save-lisp-and-die.  Janet freezes
# the same thing with `marshal`, the way jpm freezes a program into an
# executable: everything the organism evolved is written as one graph, and
# everything the binary ships -- Janet's core, every module's definitions,
# refs and state tables, the eval environment's own bindings, every shipped
# definition's binding and original value -- is written by name, through a
# dictionary every process of the build holds alike.  So a thawed closure
# calls the live binary's functions and shares its refs: late binding holds
# across a thaw.
#
# What is frozen, in one marshal so sharing between the parts survives:
#   - every registry entry: an agent definition whole (its binding and ref,
#     its value, its versions, its hooks); a shipped one's base, hooks and
#     versions;
#   - the eval environment's other bindings;
#   - every cell's record: its environment (the values its code defined),
#     its declaration, its state;
#   - the registered tools and providers.
#
# Quiescing, as upstream stops every thread before it saves its heap: the
# loaded cells are stopped first (their declarations taken back, each
# :start's stop thunk run), so nothing a cell started is in what is frozen;
# a binding still holding a fiber that has ended holds nil, so the `start
# unless running' idiom starts it again; then the cells start again.  A thaw
# starts its cells the same way, by their :start.  A value that still cannot
# be frozen -- a stream, a fiber in flight, a TLS context, a parser -- is
# never dropped in silence: each one is named with marshal's reason, and the
# rest is kept.
#
# The image file: one line `nodecode-image FORMAT LENGTH SHA256`, then the
# marshalled bytes; a cut-short or altered file is caught before a thaw.

(import ./util)
(import ./registry)
(import ./evolve)
(import ./cells)
(import ./turn)
(import ./provider)
(import ./organism)
(import ./boot)

(def format-version "The image format; a reader passes over another." 1)

(def state @{:dicts nil :shipped-env nil :forward nil :keys-digest nil})

# ---------------------------------------------------------------- the build

(def- source-stamp
  "A digest of this build's source, Janet's version and the organism's,
  taken when this module loaded (in a built executable: when it was built)."
  (let [here (or (dyn :current-file) "nodecode/freeze.janet")
        root (util/dirname (util/dirname here))
        parts @[organism/version janet/version janet/build]]
    (each dir ["nodecode" "cells"]
      (each f (sort (util/walk-files (util/path-join root dir)))
        (when (string/has-suffix? ".janet" f)
          (array/push parts f (slurp (util/path-join root dir f))))))
    (util/sha256-hex (string/join parts "\0"))))

# ------------------------------------------------------------ the dictionary

(defn- reference? [x]
  (index-of (type x) [:function :cfunction :table :array :buffer :abstract :fiber]))

(defn- module-stem [path]
  (def base (util/basename (string path)))
  (string/slice base 0 (or (string/find "." base) (length base))))

(defn- slashed [p] (string/replace-all "\\" "/" (util/resolve-path (string p))))

(def- modules-root
  "This build's module directory, absolute, with forward slashes."
  (slashed (util/dirname (or (dyn :current-file) "nodecode/freeze.janet"))))

(defn- module-name
  "PATH's name under this build's module directory without its extension
  (\"turn\", \"tui/app\"), or nil when PATH is not a module of this build."
  [path]
  (def p (slashed path))
  (def root (string modules-root "/"))
  (when (and (string/has-prefix? root p) (string/has-suffix? ".janet" p))
    (string/slice p (length root) -7)))

(defn- shipped-modules
  "This build's modules by name, as the module cache holds them: every module
  under nodecode/, its subdirectories' by their relative path (\"tui/slash\")."
  []
  (def out @{})
  (eachp [path env] module/cache
    (def name (module-name path))
    (when (and (table? env) (not= name "main"))
      (cond name (put out name env)
            (= "ncsys" (module-stem path)) (put out "ncsys" env))))
  out)

(defn mutable?
  "Whether X is a table, array, buffer, function or fiber: a value whose
  identity matters."
  [x]
  (index-of (type x) [:table :array :buffer :function :fiber]))

(defn reachable
  "Every table, array, buffer, function and fiber reachable from ROOTS, past
  what NAMED names: object -> true.  A function is followed into its
  constants (closure upvalues are not visible from Janet)."
  [roots named]
  (def seen @{})
  (def stack (array ;roots))
  (defn visit-def [d]
    (each c (or (d :constants) []) (array/push stack c))
    (each sub (or (d :defs) []) (visit-def sub)))
  (while (not (empty? stack))
    (def x (array/pop stack))
    (unless (or (nil? x) (number? x) (boolean? x) (keyword? x) (symbol? x) (string? x)
                (named x) (seen x))
      (put seen x true)
      (case (type x)
        :table (do (eachp [k v] x (array/push stack k v))
                 (when-let [p (table/getproto x)] (array/push stack p)))
        :struct (do (eachp [k v] x (array/push stack k v))
                  (when-let [p (struct/getproto x)] (array/push stack p)))
        :array (array/concat stack x)
        :tuple (array/concat stack x)
        :function (visit-def (disasm x))
        nil)))
  seen)

(defn sealed? [] (truthy? (state :forward)))

(defn seal-shipped!
  "Name every value the binary ships, once every module has loaded and
  before anything evolved: each module's bindings' values and refs (and its
  environment, when the cells' kit hands it out), the eval environment and
  its bindings, every shipped definition's binding and original value. The
  names are paths, given in sorted order, the same in every process of this
  build. main.janet seals as it loads -- in a built executable, when it is
  built, so a launch pays nothing; a boot seals when nothing did."
  []
  (unless (sealed?)
    (cells/slim-kit!)
    (def shipped-env (let [t @{}] (eachp [k v] (evolve/env) (put t k v)) t))
    (def forward @{})
    (def named @{})
    # One name a value: an imported binding is its module's own table again.
    (defn add [k v]
      (when (and (reference? v) (not (in named v)))
        (put named v true)
        (put forward (symbol "nc:" k) v)))
    (defn add-binding [k b whole]
      (when (table? b)
        (when whole (add k b))
        (add (string k "@") (b :ref))
        (add (string k "=") (b :value))))
    (def modules (shipped-modules))
    # A module's environment is held at runtime only where the cells' kit
    # hands it out; the rest are not in the image at all unless named here,
    # and naming them would carry every one -- its private bindings, its
    # docstrings -- into every launch.  Their values and refs are named.
    (def held (tabseq [e :in (values cells/kit-modules)] e true))
    # The kit holds a module as its public view (cells/slim-kit!): the view
    # whose first binding is the module's own table is that module's.
    (def view-of @{})
    (each v (keys held)
      (when-let [k (next v)] (put view-of [k (v k)] v)))
    (each m (sort (keys modules))
      (def env (modules m))
      (when (held env) (add m env))
      (eachp [k b] env
        (when-let [v (view-of [k b])] (add m v) (break)))
      (each sym (sort (keys env)) (add-binding (string m "/" sym) (env sym) false)))
    (add "eval-env" (evolve/env))
    (each sym (sort (keys shipped-env)) (add-binding (string "env/" sym) (shipped-env sym) true))
    (each name (registry/names)
      (def e (registry/entry name))
      (when (e :shipped)
        (add-binding (string "def/" name) (e :binding) true)
        (add (string "shipped/" name) (get-in e [:shipped :value]))))
    (put state :shipped-env shipped-env)
    (put state :forward forward)
    (put state :keys-digest (util/sha256-hex (string/join (sort (map string (keys forward))) "\n"))))
  true)

(put boot/hooks :seal seal-shipped!)

(defn build-stamp
  "This build: its source and the names it gives what it ships. An image
  thaws only on the build whose stamp it carries."
  []
  (seal-shipped!)
  (string/slice (util/sha256-hex (string source-stamp (state :keys-digest))) 0 16))

(defn build-label
  "The build that wrote MANIFEST (\"build\" and \"stamp\"), or this one."
  [&opt manifest]
  (if manifest
    (string (manifest "build") "+" (string/slice (string (or (manifest "stamp") "")) 0 8))
    (string organism/version "+" (string/slice (build-stamp) 0 8))))

(defn dicts
  "[forward reverse] for unmarshal and marshal: Janet's core by its own names
  first (as `make-image-dict' does), then what this build ships."
  []
  (seal-shipped!)
  (or (state :dicts)
      (let [core (env-lookup root-env)]
        (put state :dicts [(table/setproto core (state :forward))
                           (table/setproto (invert core) (invert (state :forward)))])
        (state :dicts))))

(defn shipped-binding
  "The binding the binary ships for NAME in the eval environment, or nil."
  [name]
  (seal-shipped!)
  (get (state :shipped-env) name))

# ------------------------------------------------------------- freezing

(defn- marshal-error [x rdict]
  (try (do (marshal x rdict) nil) ([e] (string e))))

(defn- culprit
  "Where inside X marshal stops, as [path reason]: the deepest table, struct,
  array or tuple member that cannot be frozen."
  [x rdict path depth]
  (def reason (marshal-error x rdict))
  (when reason
    (or (when (< depth 6)
          (cond
            (dictionary? x)
            (some (fn [[k v]] (culprit v rdict [;path k] (inc depth)))
                  (sort-by |(string/format "%j" (first $)) (pairs x)))
            (indexed? x)
            (some (fn [[i v]] (culprit v rdict [;path i] (inc depth))) (pairs x))))
        [path reason])))

(defn- describe-culprit [[path reason]]
  (def p (filter |(not (index-of $ [:ref :value :base :binding 0])) path))
  (string (if (empty? p) "" (string (string/join (map |(string/format "%j" $) p) " ") ": ")) reason))

(defn- entry-item
  "What is frozen of registry entry E: an agent definition whole, a shipped
  one's evolvable part."
  [e]
  (if (e :shipped)
    @{:name (e :name) :shipped true :kind (e :kind) :base (e :base) :hooks (e :hooks)
      :versions (e :versions) :probation (e :probation)}
    e))

(defn- agent-binding? [name binding]
  (when-let [e (registry/entry name)] (= binding (e :binding))))

(defn- items
  "Everything that is frozen, one item a definition, binding, cell, tool or
  provider: [{:kind :name :value}]."
  []
  (def out @[])
  (each name (registry/names)
    (array/push out {:kind :defs :name (symbol name) :value (entry-item (registry/entry name))}))
  (eachp [k b] (evolve/env)
    (unless (or (= b (shipped-binding k)) (agent-binding? k b))
      (array/push out {:kind :env :name k :value b})))
  (eachp [n rec] (cells/state :cells)
    (def r (table/clone rec))
    (put r :undo nil)
    (array/push out {:kind :cells :name n :value r}))
  (eachp [n t] turn/tools (array/push out {:kind :tools :name n :value t}))
  (eachp [n p] provider/registered-providers (array/push out {:kind :providers :name n :value p}))
  out)

(defn forget-dead-fibers
  "Set every agent binding (eval environment, cell environments) holding a
  fiber that has ended to nil, so code that starts its fiber unless one is
  held starts it again. Returns how many were set."
  []
  (var n 0)
  (defn sweep [env shipped]
    (eachp [k b] env
      (when (and (table? b) (not (and shipped (= b (shipped-binding k)))))
        (def v (if (b :ref) (get (b :ref) 0) (b :value)))
        (when (and (fiber? v) (index-of (fiber/status v) [:dead :error]))
          (if (b :ref) (put (b :ref) 0 nil) (put b :value nil))
          (++ n)))))
  (sweep (evolve/env) true)
  (eachp [_ rec] (cells/state :cells) (when (rec :env) (sweep (rec :env) false)))
  n)

(defn freeze-state
  "This organism's evolved state as bytes, EXTRA (a table) riding along:
  [bytes unsaved], UNSAVED a list of {\"name\" \"kind\" \"reason\"} for what
  could not be frozen. The caller quiesces first (`freeze`)."
  [&opt extra]
  (def [_ rdict] (dicts))
  (def payload @{:format format-version :defs @[] :env @{} :cells @{} :tools @{} :providers @{}
                 :extra (or extra @{})})
  (def unsaved @[])
  (each it (items)
    (if-let [reason (marshal-error (it :value) rdict)]
      (let [v (it :value)
            # A definition is judged by its live value first: the clearest reason.
            c (or (when (= :defs (it :kind)) (culprit (v :base) rdict [] 0))
                  (culprit v rdict [] 0))]
        (array/push unsaved @{"name" (string (it :name)) "kind" (string/trim (string (it :kind)) "s")
                              "reason" (if c (describe-culprit c) reason)}))
      (if (= :defs (it :kind))
        (array/push (payload :defs) (it :value))
        (put-in payload [(it :kind) (it :name)] (it :value)))))
  [(marshal payload rdict) unsaved])

(defn freeze
  "Quiesce this organism -- its cells stopped, fibers that ended forgotten --
  freeze it (`freeze-state`), and start its cells again. [bytes unsaved]."
  [&opt extra]
  (def stopped (cells/quiesce!))
  (defer (cells/revive! stopped)
    # What the stop thunks ended runs to its end before it is looked at.
    (ev/sleep 0.01)
    (forget-dead-fibers)
    (freeze-state extra)))

# ------------------------------------------------------------ the image file

(def- magic "nodecode-image ")

(defn write-image
  "Write BYTES as the image file P, private, through P.saving and a rename:
  a write that dies half-way never stands where a reader looks."
  [p bytes]
  (def tmp (string p ".saving"))
  (when (util/exists? tmp) (os/rm tmp))
  (util/mkdirp (util/dirname p))
  (def f (file/open tmp :wb))
  (file/write f (string magic format-version " " (length bytes) " " (util/sha256-hex bytes) "\n"))
  (file/write f bytes)
  (file/flush f)
  (file/close f)
  (unless util/windows? (os/chmod tmp 8r600))
  (util/rename-over tmp p)
  (os/stat p :size))

(defn- image-header
  "[header-length length digest] the image file at P declares, or nil."
  [p]
  (def f (try (file/open p :rb) ([_] nil)))
  (when f
    (defer (file/close f)
      (def line (string (or (file/read f :line) "")))
      (when (string/has-prefix? magic line)
        (def [v n digest] (string/split " " (util/trim (string/slice line (length magic)))))
        (when (and (= v (string format-version)) (scan-number (or n "")) digest)
          [(length line) (scan-number n) digest])))))

(defn image-complete?
  "Whether the image file at P is whole: as long as its header says, and of
  the digest it names."
  [p]
  (when-let [[skip n digest] (image-header p)]
    (def bytes (slurp p))
    (and (= (length bytes) (+ skip n))
         (= digest (util/sha256-hex (string/slice bytes skip))))))

(defn read-image
  "The frozen state in the image file at P, ready to thaw."
  [p]
  (def [forward _] (dicts))
  (def [skip _ _] (or (image-header p) (error (string p " is not an image"))))
  (def payload (unmarshal (buffer/slice (slurp p) skip) forward))
  (unless (and (dictionary? payload) (= format-version (payload :format)))
    (error (string p " is not an image this build reads")))
  payload)

# ------------------------------------------------------------- thawing

(defn reset-env!
  "The eval environment's own bindings back to what the binary ships."
  []
  (seal-shipped!)
  (def env (evolve/env))
  (each k (keys env)
    (unless (or (shipped-binding k) (registry/entry k)) (put env k nil)))
  (eachp [k b] (state :shipped-env) (put env k b)))

(defn thaw!
  "Make PAYLOAD's state this organism's: definitions, bindings, tools,
  providers, then the cells, each started again by its :start. Returns the
  shipped names the payload holds and this build does not."
  [payload]
  (def env (evolve/env))
  (def missing @[])
  (each it (payload :defs)
    (def name (it :name))
    (if (it :shipped)
      (if-let [e (registry/entry name)]
        (do (each k [:base :hooks :versions :kind :probation] (put e k (it k)))
          (registry/reinstall! e))
        (array/push missing (string name)))
      (do (put-in registry/state [:defs name] it)
        (put env name (it :binding)))))
  (eachp [k b] (payload :env) (put env k b))
  (eachp [k t] (payload :tools) (put turn/tools k t))
  (eachp [k p] (payload :providers) (put provider/registered-providers k p))
  (eachp [n rec] (payload :cells) (put-in cells/state [:cells n] rec))
  (cells/revive! (sort (seq [[n r] :pairs (payload :cells) :when (= :loaded (r :status))] n)))
  missing)

(defn reset-all!
  "Every cell down, every definition and binding back to what the binary
  ships: before a thaw replaces the evolved state of a running organism."
  []
  (def floor (registry/floor-engaged?))
  (registry/lower-floor!)
  (defer (when floor (registry/engage-floor!))
    (boot/reset-evolved!)
    (reset-env!)))
