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
#     object);
#   - nor any value of a module another pack carries (each pack would unpack
#     its own copy).
#
# Besides the TUI, the modules eager ones reach only when called (the import
# walk, the image codecs, the ACP agent) are declared as slots
# (slot.janet) where they are called, and packed here by `pack-slots!`,
# deflated.  The TUI's pack is not: a shell opens on it, and inflating it in
# Janet would cost the shell's first frame a tenth of a second.  A process
# that will never open it -- the organism first of all -- lets go of it
# (`release!`), and its memory sheds the image's copy.

(import ./util)
(import ./freeze)
(import ./slot)
(import ./image/zlib)

(def- packed-modules "Module path -> the pack that carries it, as packs are built." @{})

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

(defn- reverse-dict
  "Names for marshalling a pack. A native function the seal names goes by
  that name: unpacked, the forward dictionary has it, and the `native:'
  name, which only this build process knows, would unpack as nil."
  []
  (def forward (invert (freeze/state :forward)))
  (def names (core-names))
  (eachp [v n] (table/clone names)
    (when (and (cfunction? v) (forward v) (string/has-prefix? "native:" n)) (put names v nil)))
  (table/setproto names forward))

(defn- exports-of [env syms]
  (tabseq [s :in syms
           :let [b (or (get env s) (error (string "the packed module binds no " s)))]]
    s (if (b :ref) (get (b :ref) 0) (b :value))))

(defn pack
  "The values the module at PATH (as `require` takes it, from FILE when
  given, else the calling module) binds to SYMS, packed for the built image:
  a table `resolve` unpacks.  Call after `freeze/seal-shipped!` and after
  every eager import.  Run from source, the module is simply required."
  [path syms &opt file]
  (defn req [] (if file (with-dyns [:current-file file] (require path)) (require path)))
  (if (not (util/building?))
    @{:path path :exports (exports-of (req) syms)}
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
      (def env (req))
      (def added (filter |(not (index-of $ before)) (keys module/cache)))
      (when (empty? added) (error (string path " is already loaded eagerly: nothing to pack")))
      # Loading it changed nothing the eager image holds.
      (def eager-after (snapshot))
      (def changed (sort (seq [[k v] :pairs eager-after :when (not= v (eager-before k))] (string/format "%s %s" ;k))))
      (unless (empty? changed)
        (error (string "loading " path " changed what eager modules hold: " (string/join (take 5 changed) ", ")
                       "; load what registers eagerly before the seal")))
      # It holds no unnamed copy of an eager object.
      (def eager (freeze/reachable [(freeze/state :forward) (freeze/state :shipped-env)
                                    ;(seq [p :in eager-paths :when (nil? (packed-modules p))] (module/cache p))] names))
      (def exports (exports-of env syms))
      (def mine (freeze/reachable [exports] rdict))
      (def shared (seq [x :keys mine :when (and (eager x) (freeze/mutable? x))] x))
      (unless (empty? shared)
        (error (string "packing " path " would copy " (length shared) " eager objects the dictionary does not name, e.g. "
                       (string/format "%.40q" (first shared)))))
      # Nor a copy of what another pack carries.
      (def others (seq [[p owner] :pairs packed-modules :when (and (table? (module/cache p)) (not= owner path))]
                    [p (module/cache p)]))
      (each [p e] others
        (each [k b] (own e)
          (def v (if (b :ref) (b :ref) (b :value)))
          (when (and (freeze/mutable? v) (mine v))
            (error (string "packing " path " would copy " p "'s " k ", which another pack carries: "
                           "reach it through that pack's slot")))))
      (each p added (put packed-modules p path))
      @{:path path :bytes (string (marshal exports rdict)) :modules (sort added)})))

(defn pack-slots!
  "Pack every slot declared (slot.janet) that is not packed yet: call where
  `pack` may be called.  Run from source, nothing is packed: a slot's module
  is required when it is first used."
  []
  (when (util/building?)
    (each s slot/slots
      (unless (or (s :bytes) (s :exports))
        (def p (pack (s :path) (s :syms) (s :file)))
        # Deflated: unpacked once, if ever, so it rides the image -- and every
        # launch's memory -- at half its size for a few milliseconds then.
        (put s :size (length (p :bytes)))
        (put s :bytes (string (zlib/deflate-packed (p :bytes))))
        (put s :modules (p :modules))))))

(defn- unpack [pack]
  (def [forward _] (freeze/dicts))
  (unmarshal (if (pack :size) (zlib/inflate (pack :bytes) (pack :size)) (pack :bytes)) forward))

(put slot/state :unpack unpack)

(defn resolve
  "The value the module PACK carries binds to SYM, the pack unpacked the
  first time."
  [pack sym]
  (when (pack :released)
    (error (string (pack :path) " was released: this process said it would never unpack it")))
  (slot/resolve pack sym))

(defn release!
  "Let go of PACK's bytes in a process that will never unpack it (the
  organism never opens the TUI): the image's copy of them is then garbage,
  and a launch's memory sheds it at the next collection."
  [pack]
  (unless (pack :exports)
    (put pack :bytes nil)
    (put pack :released true)))
