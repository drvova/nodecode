# lazy.janet -- modules the built executable carries packed and unpacks the
# first time they are used.
#
# SPDX-License-Identifier: MIT
#
# A built Janet executable unmarshals its whole image before `main` runs, so
# every launch pays -- in time, in memory, in what each collection marks --
# for all the code the binary ships, whatever the command needs.  The code
# only some commands reach (the full-screen TUI: a client's, never the
# organism's) is packed instead: marshalled when the executable is built,
# through the snapshot dictionary (freeze.janet), which names every value
# the eager image holds, so the packed code refers to the live modules'
# functions, refs and state by name and shares them once unpacked.  The
# image carries the pack as one string; `resolve` unmarshals it on first use.
#
# Run from source, nothing is packed: `pack` requires the module as an
# import would.
#
# Building checks what makes a pack safe, and refuses one that is not:
#   - loading the packed modules changed nothing the eager image holds (a
#     module that registers into eager state at load -- a `registry/defl`, a
#     hook -- must load eagerly, before the seal);
#   - the pack holds no copy of an eager table, array, buffer or function the
#     dictionary does not name (unpacked, it would be a second, diverging
#     object).

(import ./util)
(import ./freeze)

(defn- core-names
  "Janet's core by its own names, and the native modules' functions."
  []
  (def names (invert (env-lookup root-env)))
  (eachp [path e] module/cache
    (when (table? e)
      (eachp [k b] e
        (when (and (table? b) (cfunction? (b :value)) (nil? (names (b :value))))
          (put names (b :value) (symbol "native:" path ":" k))))))
  names)

(defn- reverse-dict []
  (table/setproto (core-names) (invert (freeze/state :forward))))

(defn- exports-of [env syms]
  (tabseq [s :in syms
           :let [b (or (get env s) (error (string "the packed module binds no " s)))]]
    s (if (b :ref) (get (b :ref) 0) (b :value))))

(defn pack
  "The values the module at PATH (as `require` takes it) binds to SYMS,
  packed for the built image: a table `resolve` unpacks.  Call after
  `freeze/seal-shipped!` and after every eager import.  Run from source, the
  module is simply required."
  [path syms]
  (if (not (util/building?))
    @{:path path :exports (exports-of (require path) syms)}
    (do
      (unless (freeze/sealed?) (error "lazy/pack before the seal"))
      (def rdict (reverse-dict))
      (def before (keys module/cache))
      (def names (core-names))
      # Each eager module's own bindings, by value, before and after the
      # load: each marshalled with every other module's values named.
      (def eager-paths (seq [[p e] :pairs module/cache :when (table? e)] p))
      (defn own [e] (seq [[k b] :pairs e :when (and (table? b) (not (string/find "/" (string k))))] [k b]))
      (def all-names (table/clone names))
      (each p eager-paths
        (each [k b] (own (module/cache p))
          (when-let [v (b :value)] (when (freeze/mutable? v) (put all-names v (symbol p ":" k "="))))
          (when-let [r (b :ref)] (put all-names r (symbol p ":" k "@")))))
      (defn snapshot []
        (def out @{})
        (each p eager-paths
          (def mine (own (module/cache p)))
          (def nm (table/clone all-names))
          (each [_ b] mine
            (when (freeze/mutable? (b :value)) (put nm (b :value) nil))
            (when (b :ref) (put nm (b :ref) nil)))
          (each [k b] mine
            (put out [p k] (try (string (marshal (if (b :ref) (get (b :ref) 0) (b :value)) nm))
                             ([e] (string "unmarshallable: " e))))))
        out)
      (def eager-before (snapshot))
      (def env (require path))
      (def added (filter |(not (index-of $ before)) (keys module/cache)))
      (when (empty? added) (error (string path " is already loaded eagerly: nothing to pack")))
      # Loading it changed nothing the eager image holds.
      (def eager-after (snapshot))
      (def changed (sort (seq [[k v] :pairs eager-after :when (not= v (eager-before k))] (string/format "%s %s" ;k))))
      (unless (empty? changed)
        (error (string "loading " path " changed what eager modules hold: " (string/join (take 5 changed) ", ")
                       "; load what registers eagerly before the seal")))
      # It holds no unnamed copy of an eager object.
      (def eager (freeze/reachable [(freeze/state :forward) (freeze/state :shipped-env) ;(map module/cache eager-paths)] names))
      (def exports (exports-of env syms))
      (def mine (freeze/reachable [exports] rdict))
      (def shared (seq [x :keys mine :when (and (eager x) (freeze/mutable? x))] x))
      (unless (empty? shared)
        (error (string "packing " path " would copy " (length shared) " eager objects the dictionary does not name, e.g. "
                       (string/format "%.40q" (first shared)))))
      @{:path path :bytes (string (marshal exports rdict)) :modules (sort added)})))

(defn resolve
  "The value the module PACK carries binds to SYM, the pack unpacked the
  first time."
  [pack sym]
  (def exports
    (or (pack :exports)
        (let [[forward _] (freeze/dicts)
              e (unmarshal (pack :bytes) forward)]
          (put pack :exports e)
          (put pack :bytes nil)
          e)))
  (or (get exports sym) (error (string (pack :path) " packs no " sym))))
